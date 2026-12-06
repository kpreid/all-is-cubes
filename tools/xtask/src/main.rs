//! Build/test operations for All is Cubes.
//!
//! This is an instance of the `cargo-xtask` pattern as described by
//! <https://github.com/matklad/cargo-xtask>.

// TODO: See if we can abstract the logic to "do <action> to all packages with <features/targets>"
// action can be "build", "test", or "lint"
// features and targets partially overlap e.g. wasm is mutually exclusive with rayon
//
// We might or might not want to reduce this to "compute all the primitive combinations, then find the minimal set of cargo commands to produce this effect".
// That might be overkill or it might be straightforward.

// TODO: Make this independent of the current directory so that it will never do surprising
// things to the current directory.

// Crate-specific lint settings. (General settings can be found in the workspace manifest.)
#![forbid(unsafe_code)]
#![expect(clippy::unwrap_used, reason = "development tooling")]

use std::collections::BTreeSet;
use std::fs;
use std::io::{self, Write as _};
use std::path::{Path, PathBuf};
use std::sync::LazyLock;

use anyhow::Context as _;
use anyhow::Error as ActionError;
use cargo_metadata::PackageId;
use xshell::{Shell, cmd};

// -------------------------------------------------------------------------------------------------

mod args;
use args::{Profile, Scope, UpdateTo, XtaskArgs, XtaskCommand};

mod config;

mod context;
use context::*;

mod fs_ops;
use fs_ops::{copy_file_with_context, directory_tree_contents, newer_than};

mod reporting;
use reporting::*;

mod development_files;

// -------------------------------------------------------------------------------------------------

/// Kludge: Certain behavior is tweaked when running in a CI environment.
/// This constant centralizes where such detection is used.
const CI: bool = option_env!("CI").is_some();

fn main() -> Result<(), ActionError> {
    let sh = &Shell::new()?;

    let config @ config::Config {
        browser,
        verbosity: config::Verbosity {},
    } = config::load_user_config()?;

    let main_metadata = cargo_metadata::MetadataCommand::new()
        .manifest_path(PROJECT_DIR.join("Cargo.toml"))
        .exec()?;

    // Can't use build.warnings when linting on unstable/future toolchains, because they might
    // have new `renamed_and_removed_lints` that should be ignored, but build.warnings doesn’t
    // implement ignoring them:
    //   <https://github.com/rust-lang/cargo/issues/17193>
    let use_lint_config_to_deny_warnings = CI && {
        let rustc_version_output = sh.cmd("rustc").arg("--version").output().unwrap().stdout;
        let rustc_version_output = str::from_utf8(&rustc_version_output).unwrap();
        rustc_version_output.contains("nightly") || rustc_version_output.contains("beta")
    };

    // Using a channel for the time log instead of a `Vec<Timing>` is overkill,
    // but neatly avoids borrow conflicts.
    let (time_log_tx, time_log_rx) = std::sync::mpsc::channel::<Timing>();

    let (context, command) = {
        let XtaskArgs {
            command,
            scope,
            timings,
            quiet,
        } = <XtaskArgs as clap::Parser>::parse();
        let context = Context {
            original_config: config,
            sh,
            browser,
            cargo_timings: timings,
            cargo_quiet: quiet,
            time_log_quiet: quiet,
            use_lint_config_to_deny_warnings,
            scope,
            main_metadata,
            time_log_tx,
        };
        (context, command)
    };

    run_command(&context, command)?;

    let Context { time_log_quiet, .. } = { context }; // closes time_log_tx
    if !time_log_quiet {
        for t in time_log_rx {
            eprintln!("{t}");
        }
    }

    Ok(())
}

fn run_command(context: &Context<'_>, command: XtaskCommand) -> Result<(), ActionError> {
    match command {
        XtaskCommand::Init {
            overwrite,
            quiet_tasks,
        } => {
            development_files::write_development_files(context, overwrite, quiet_tasks)?;
            if context.scope.includes_main_workspace() {
                build_web(context, Profile::Dev)?; // includes installing wasm tools
            }
        }
        XtaskCommand::SystemPackages { package_command } => {
            if cfg!(target_os = "linux") {
                // TODO: Check that we’re on Ubuntu or other Debian, not just Linux

                // When updating this list, also update the list in all-is-cubes-desktop/README.md
                const SYS_PACKAGES: &[&str] = &[
                    // Needed for windowing.
                    "libxrandr-dev",
                    "xorg-dev",
                    "libx11-xcb-dev",
                    "libwayland-dev", // provides the library called `wayland-client`
                    // Needed for audio via `kira`
                    "libasound2-dev",
                    // Needed for gamepad input via `gilrs`
                    "libudev-dev",
                    // Needed for rendering
                    "mesa-vulkan-drivers",
                ];

                match package_command {
                    args::SystemPackagesCommand::Print => {
                        for package in SYS_PACKAGES {
                            println!("{package}");
                        }
                    }
                    args::SystemPackagesCommand::SudoInstall => {
                        cmd!(context.sh, "sudo apt-get update").run()?;
                        cmd!(context.sh, "sudo apt-get -y install").args(SYS_PACKAGES).run()?;
                    }
                }
            } else {
                anyhow::bail!("the system-packages command only applies to Debian-descended Linux");
            }
        }
        XtaskCommand::Test { no_run } => {
            print_revision(context, false);
            do_for_all_packages(
                context,
                if no_run {
                    TestOrCheck::BuildTests
                } else {
                    TestOrCheck::Test
                },
                Features::Default,
            )?;
        }
        XtaskCommand::TestMore { no_run } => {
            print_revision(context, false);
            exhaustive_test(
                context,
                if no_run {
                    TestOrCheck::BuildTests
                } else {
                    TestOrCheck::Test
                },
            )?;
        }
        XtaskCommand::Lint => {
            print_revision(context, false);
            do_for_all_packages(context, TestOrCheck::Lint, Features::Default)?;

            // Build docs to verify that there are no broken doc links.
            // This applies to the main workspace & target only, because there are no
            // libraries with docs elsewhere.
            if context.scope.includes_main_workspace() {
                build_documentation(context)?;
            }
        }
        XtaskCommand::CheckFeatures => {
            print_revision(context, false);
            do_for_all_packages(
                context,
                // No Clippy for better throughput; pragmatically we care about "does it build"
                // much more than the more pedantic lints, and this will still give us dead code
                // and unused imports warnings.
                // Note that this does not fail on warnings.
                TestOrCheck::Check,
                Features::Powerset,
            )?;
        }
        XtaskCommand::Doc => {
            assert!(context.scope.includes_main_workspace());
            build_documentation(context)?;
        }
        XtaskCommand::Fmt => {
            context.do_for_all_workspaces(|_| {
                context.cargo().arg("fmt").run()?;
                Ok(())
            })?;
        }
        XtaskCommand::Clean => {
            context.do_for_all_workspaces(|_| {
                context.cargo().arg("clean").run()?;
                Ok(())
            })?;
            // TODO: also remove all-is-cubes-wasm/{dist,pkg}, but do it with more sanity checks
        }
        XtaskCommand::Fuzz { duration } => {
            assert!(context.scope.includes_fuzz_workspace());

            let metadata = cargo_metadata::MetadataCommand::new()
                .manifest_path("fuzz/Cargo.toml")
                .exec()
                .unwrap();
            let [fuzzpkg]: [PackageId; 1] = (metadata.workspace_members)
                .clone()
                .try_into()
                .expect("Didn't find only one package");
            for target in metadata[&fuzzpkg].targets.iter() {
                // Note that a timeout is specified because if any one fuzz task takes
                // more than a fraction of a second, that's a sign that something has
                // gone wrong, because all of the things we are fuzzing are supposed to
                // be fast.
                let timeout_seconds = match target.name.as_str() {
                    // TODO: we don't really want to spend this much time on a
                    // block evaluation, but right now, we don't have good strategies
                    // to cap it without interfering with intended uses.
                    // Eventually we should implement some sort of evaluation cost model
                    // that deterministically limits how much time is spent on one
                    // (just like the recursion limit currently does).
                    "fuzz_block_eval" => 15,
                    // also does a bunch of block eval stuff
                    "fuzz_mesh" => 30,
                    _ => 5,
                };

                cmd!(context.sh, "cargo +nightly fuzz run")
                    .env("RUST_BACKTRACE", "1")
                    .arg(&target.name)
                    .arg("--")
                    .arg(format!("-timeout={timeout_seconds}"))
                    .arg(format!("-max_total_time={duration}"))
                    .run()?;
            }
        }
        XtaskCommand::Miri { nextest_args } => {
            assert!(context.scope.includes_main_workspace());
            print_revision(context, false);

            for features in [
                // Test our std-using configuration.
                "std",
                // Test our std-avoiding configuration.
                // `bevy_platform/std` enables use of std syscalls for time to avoid ones that Miri
                // doesn’t understand.
                "bevy_platform/std",
            ] {
                cmd!(context.sh, "cargo +nightly miri nextest run")
                    .args(["--features", features])
                    // All tests in all-is-cubes-base.
                    .args([
                        "--package=all-is-cubes-base",
                        "--filterset=package(all-is-cubes-base)",
                    ])
                    // Only `universe::*` tests in all-is-cubes.
                    .args([
                        "--package=all-is-cubes",
                        "--filterset=package(all-is-cubes) and test(/^universe::/)",
                    ])
                    .args(&nextest_args)
                    .run()?;
            }
        }
        XtaskCommand::BinSize => {
            // force print revision because we want --quiet to still be informative
            print_revision(context, true);
            measure_binary_sizes(context)?;
        }
        XtaskCommand::RunGameServer { server_args } => {
            build_web(context, Profile::Dev)?;

            let mut cmd = std::process::Command::new(context.cargo_path());
            cmd.arg("run")
                .args(context.cargo_build_args())
                .arg("--bin=aic-server")
                .arg("--features=embed")
                .arg("--")
                .args(server_args);

            cfg_select! {
                unix => {
                    // exec instead of spawn cooperates better with bacon.
                    // Though really I think bacon should be defaulting to TERM instead of KILL.
                    let error = std::os::unix::process::CommandExt::exec(&mut cmd);
                    return Err(error.into());
                }
                _ => {
                    cmd.spawn()?.wait()?;
                }
            }
        }
        XtaskCommand::BuildWebRelease => {
            print_revision(context, false);

            // We only generate the license file in release builds, to save time.
            generate_wasm_licenses_file(context)?;

            build_web(context, Profile::Release)?;
        }
        XtaskCommand::Update {
            to,
            dry_run,
            additional_args,
        } => {
            let mut cargo_update_args: Vec<&str> = Vec::new();
            if dry_run {
                cargo_update_args.push("--dry-run");
            }
            cargo_update_args.extend(additional_args.iter().map(String::as_str));

            match to {
                UpdateTo::Locked => {
                    eprintln!("Doing nothing because update type is {to:?}.");
                }
                UpdateTo::Latest => {
                    context.do_for_all_workspaces(|_| {
                        // Note: The `fuzz` workspace lock file is ignored in version control.
                        // But we do want to occasionally update it anyway.
                        context.cargo().arg("update").args(&cargo_update_args).run()?;
                        Ok(())
                    })?;
                }
                UpdateTo::Minimal => {
                    context.do_for_all_workspaces(|_| {
                        // can't use cargo() to invoke rustup
                        cmd!(context.sh, "cargo +nightly")
                            .args(["update", "-Zdirect-minimal-versions"])
                            .args(&cargo_update_args)
                            .run()?;
                        Ok(())
                    })?;
                }
            }
        }
        XtaskCommand::CheckDeps => {
            print_revision(context, false);
            // Note when changing this command set: .github/workflows/ci.yml performs the same
            // operations but broken out into separate jobs.
            context.do_for_all_workspaces(|ws| {
                if ws != Workspace::Fuzz {
                    context.cargo().args(["deny", "check"]).run()?;
                }
                Ok(())
            })?;

            context.do_for_all_workspaces(|_| {
                cmd!(context.sh, "cargo +nightly")
                    // Don’t error out on too-new deps.
                    // This is safe because it’s a dry run.
                    .env("CARGO_RESOLVER_INCOMPATIBLE_PUBLISH_AGE", "allow")
                    .args([
                        "update",
                        "-Zdirect-minimal-versions",
                        "--dry-run",
                        "--quiet",
                    ])
                    .run()?;
                Ok(())
            })?;
        }
        XtaskCommand::SetVersion { version } => {
            /// Given a dependency table entry like `foo = "1.2.3"` or
            /// `foo = { version = "1.2.3" }`, find the version field.
            /// Returns None if there is no such field.
            fn find_version_field(input: &mut toml_edit::Item) -> Option<&mut toml_edit::Item> {
                match input {
                    toml_edit::Item::None => None,
                    toml_edit::Item::Value(toml_edit::Value::String(_)) => Some(input),
                    table_like => match &mut table_like["version"] {
                        // Don't add a version that didn't exist.
                        toml_edit::Item::None => None,
                        value @ toml_edit::Item::Value(_) => Some(value),
                        v => panic!("unexpected structure {v:?}"),
                    },
                }
            }

            assert_eq!(context.scope, Scope::All);

            let new_version_value: toml_edit::Item = toml_edit::value(version.as_str());
            for manifest_dir in ALL_NONTEST_PACKAGES.into_iter().chain(["."]) {
                let manifest_path = format!("{manifest_dir}/Cargo.toml");
                eprint!("Editing {manifest_path}...");
                let _ = io::stderr().flush();

                let mut manifest: toml_edit::DocumentMut =
                    fs::read_to_string(&manifest_path)?.parse()?;

                // For packages only
                let package_version_text = if manifest_dir != "." {
                    assert_eq!(manifest["package"]["name"].as_str(), Some(manifest_dir));

                    // Update version of the package itself
                    manifest["package"]["version"] = new_version_value.clone();
                    "package version and "
                } else {
                    ""
                };

                // Update versions of dependencies in workspace or packages
                let deps_table = if manifest_dir == "." {
                    manifest["workspace"]["dependencies"].as_table_mut()
                } else {
                    manifest["dependencies"].as_table_mut()
                };
                let mut count_deps = 0;
                for version_field in deps_table
                    .expect("dependencies not a table")
                    .iter_mut()
                    .filter(|(dep_key, _)| ALL_NONTEST_PACKAGES.contains(&dep_key.get()))
                    .filter_map(|(_, dep_value)| find_version_field(dep_value))
                {
                    *version_field = new_version_value.clone();
                    count_deps += 1;
                }

                fs::write(&manifest_path, manifest.to_string())?;
                eprintln!("wrote {package_version_text}{count_deps} deps.");
            }
            eprint!(
                "Versions updated. Manual updates are still needed for:\n\
                • Changelog\n\
                • Documentation links in all-is-cubes/README.md\n\
                "
            );
        }
        XtaskCommand::PublishAll { for_real } => {
            assert_eq!(context.scope, Scope::All);
            print_revision(context, true);

            exhaustive_test(context, TestOrCheck::Test)?;

            let maybe_dry = if for_real { vec![] } else { vec!["--dry-run"] };

            let package_args = ALL_NONTEST_PACKAGES
                .into_iter()
                .filter(|&p| {
                    // Not published to crates.io; intended to work only with its accompanying
                    // HTML+JS.
                    p != "all-is-cubes-wasm"
                })
                .map(|p| format!("--package={p}"));

            context
                .cargo()
                .arg("publish")
                .args(maybe_dry.iter().copied())
                .args(package_args)
                .run()?;
        }
    }

    Ok(())
}

// -------------------------------------------------------------------------------------------------

/// List of all packges that are part of the application and not development tools.
///
/// * This is more than all *published* packages, because `all-is-cubes-wasm` is not
///   currently published.
/// * It must be ordered with dependencies before dependents, to allow `publish-all`
///   to succeed.
///
/// TODO: fetch this list (or at least cross-check it) using `cargo metadata`.
///
/// See also [`Context::do_for_all_workspaces`].
const ALL_NONTEST_PACKAGES: [&str; 11] = [
    "all-is-cubes-base",
    "all-is-cubes",
    "all-is-cubes-render",
    "all-is-cubes-ui",
    "all-is-cubes-content",
    "all-is-cubes-mesh",
    "all-is-cubes-gpu",
    "all-is-cubes-port",
    "all-is-cubes-desktop",
    "all-is-cubes-wasm",
    "all-is-cubes-server",
];

const TARGET_WASM: &str = "--target=wasm32-unknown-unknown";

// Test all combinations of situations (that we've bothered to program test
// setup for).
fn exhaustive_test(context: &Context<'_>, op: TestOrCheck) -> Result<(), ActionError> {
    assert!(context.scope.includes_main_workspace());

    build_web(context, Profile::Dev)?;

    do_for_all_packages(context, op, Features::AllAndNothing)?;
    Ok(())
}

fn static_web_app_out_dir(profile: Profile) -> PathBuf {
    PROJECT_DIR.join(format!("all-is-cubes-wasm/target/web-app-{profile}"))
}

/// Build the WASM and other 'client' files that the web server might need.
/// Needed for build whenever `all-is-cubes-server` is being tested/run with
/// the `embed` feature; needed to run the server regardless.
fn build_web(context: &Context<'_>, profile: Profile) -> Result<(), ActionError> {
    // Currently, wasm is considered part of the main workspace scope,
    // even though it is actually a separate workspace. This is a bug.
    // <https://github.com/kpreid/all-is-cubes/issues/270>
    // <https://github.com/kpreid/all-is-cubes/issues/410>
    assert!(context.scope.includes_main_workspace());

    let wasm_package_dir: &Path = &PROJECT_DIR.join("all-is-cubes-wasm");

    ensure_wasm_tools_installed(context)?;

    // Run the compilation if needed, which ensures that the wasm binary is fresh.
    // We do this explicitly because wasm-pack release builds run `wasm-opt` unconditionally,
    // and we want to do modification time checks instead.
    {
        let _t = context.capture_time(format!("wasm cargo build --{profile}"));

        // Change directory so the `.cargo/config.toml` file takes effect
        // (--manifest-path is not sufficient).
        let _d = context.sh.push_dir(wasm_package_dir);

        context
            .cargo()
            .arg("build")
            .arg("--profile")
            .arg(<&str>::from(profile))
            .arg(TARGET_WASM)
            .args(context.cargo_build_args())
            .run()?;
    }

    // Directory we ask wasm-pack to write its output (modified wasm and generated JS) to.
    let wasm_pack_out_dir = wasm_package_dir.join(format!("target/wasm-pack-{profile}"));
    fs::create_dir_all(&wasm_pack_out_dir)?;
    // Directory where we write the files that make up the all-static web version of All is Cubes,
    // which are made from wasm_pack_out_dir and our static files.
    let static_web_app_out_dir = &static_web_app_out_dir(profile);
    fs::create_dir_all(static_web_app_out_dir)?;

    // Run wasm-pack if and only if we need to because the `cargo build` output is newer than
    // the wasm-pack generated JS.
    if newer_than(
        [PathBuf::from_iter([
            wasm_package_dir,
            Path::new("target/wasm32-unknown-unknown"),
            profile.target_subdirectory_name(),
            Path::new("all_is_cubes_wasm.wasm"),
        ])],
        [wasm_pack_out_dir.join("all_is_cubes_wasm.js")],
    ) {
        let _t = context.capture_time(format!("wasm-pack build --{profile}"));

        // Change directory so the `.cargo/config.toml` file takes effect
        // (--manifest-path is not sufficient).
        let _d = context.sh.push_dir(wasm_package_dir);

        let mut cmd = cmd!(context.sh, "wasm-pack")
            .args(context.cargo_quiet.then_some("--quiet"))
            .args(["build", "--target=web"])
            .arg("--out-dir")
            .arg(
                wasm_pack_out_dir
                    .canonicalize()
                    .with_context(|| wasm_pack_out_dir.display().to_string())?,
            )
            .arg(format!("--{profile}"));
        cmd.set_quiet(context.cargo_quiet);
        cmd.run()?;
    }

    // Combine the static files and build results in the same way that webpack used to
    // (This will need replacement if we get subdirectories)
    let wasm_pack_output_files: BTreeSet<PathBuf> = {
        let mut set = BTreeSet::from([
            // There are lots of other files in pkg which we do not need
            PathBuf::from("all_is_cubes_wasm_bg.wasm"),
            PathBuf::from("all_is_cubes_wasm.js"),
            PathBuf::from("snippets"), // note this gets only the dir but not the contents
        ]);
        set.extend(directory_tree_contents(
            &wasm_pack_out_dir,
            &wasm_pack_out_dir.join("snippets/"),
        )?);
        set
    };
    // Path for our non-compiled static files that should be included.
    let static_input_files_path = &wasm_package_dir.join("static");
    let static_files = directory_tree_contents(static_input_files_path, static_input_files_path)?;
    // Path where the wasm and js files are put.
    let web_client_dir = static_web_app_out_dir.join("client/");
    fs::create_dir_all(static_web_app_out_dir)?;
    for src_file in &static_files {
        copy_file_with_context(
            &static_input_files_path.join(src_file),
            &static_web_app_out_dir.join(src_file),
        )?;
    }
    for src_file in &wasm_pack_output_files {
        copy_file_with_context(
            &wasm_pack_out_dir.join(src_file),
            &web_client_dir.join(src_file),
        )?;
    }

    // Copy the font used for HTML text (borrowed from test expectations so we don't have to
    // also run the exporter for it).
    copy_file_with_context(
        &PROJECT_DIR.join("all-is-cubes-port/tests/port-files/ttf/expected/system16.ttf"),
        &web_client_dir.join("system16.ttf"),
    )?;

    // Warn of unexpected files.
    // (In the future with more confidence, perhaps we should delete them.)
    let extra_dest_files = directory_tree_contents(static_web_app_out_dir, static_web_app_out_dir)?
        .difference(
            &wasm_pack_output_files
                .into_iter()
                .chain([PathBuf::from("system16.ttf")])
                .map(|p| Path::new("client/").join(p))
                .collect(),
        )
        .cloned()
        .collect::<BTreeSet<_>>()
        .difference(&static_files)
        .cloned()
        .collect::<BTreeSet<_>>();
    if !extra_dest_files.is_empty() {
        eprintln!(
            "Warning: possibly stale files in {static_web_app_out_dir}: {extra_dest_files:#?}",
            static_web_app_out_dir = static_web_app_out_dir.display()
        );
    }

    Ok(())
}

/// Run check or tests for all targets.
fn do_for_all_packages(
    context: &Context<'_>,
    op: TestOrCheck,
    features: Features,
) -> Result<(), ActionError> {
    if context.scope.includes_main_workspace() {
        ensure_wasm_tools_installed(context)?;

        // Ensure all-is-cubes-server build that might be looking for the web client files will
        // succeed, but don't rebuild it if we're not actually testing its behavior.
        if !(static_web_app_out_dir(Profile::Dev).exists() && op == TestOrCheck::Lint) {
            build_web(context, Profile::Dev)?;
        }
    }

    // Test everything we can with default features and target.
    // But if we're linting, then the below --all-targets run will handle that.
    if context.scope.includes_main_workspace() {
        match features {
            Features::Default => {
                {
                    let _t = context.capture_time(format!("{op:?}"));
                    op.cargo_cmd(context, &[]).run()?;
                }

                {
                    // Check no_std compatible packages with default features disabled, because
                    // that's more easily broken by accident (such as by introducing an unintended
                    // `Send` bound) then our other features.
                    //
                    // TODO: Replace this one-off list of packages with something more centralized,
                    // and shared with the CI that actually builds a no_std target.
                    let _t = context.capture_time("check aic no_std");
                    context
                        .cargo()
                        .arg(op.non_build_check_subcmd())
                        .args([
                            "--package=all-is-cubes",
                            "--package=all-is-cubes-content",
                            "--package=all-is-cubes-mesh",
                            "--package=all-is-cubes-render",
                            "--package=all-is-cubes-ui",
                            "--no-default-features",
                        ])
                        .run()?;
                }
            }

            Features::AllAndNothing => {
                {
                    let _t = context.capture_time(format!("{op:?} --all-features"));
                    op.cargo_cmd(context, &["--all-targets", "--all-features"]).run()?;
                }

                // To test with limited features, we need to run commands separately for each
                // package, as otherwise they will enable dependencies' features.
                for package_name in ALL_NONTEST_PACKAGES {
                    if package_name == "all-is-cubes-wasm" {
                        // not in main workspace, and incidentally also has no features to test
                        // TODO: make this exemption data-driven
                        continue;
                    }

                    let _t = context.capture_time(format!("{op:?} --package {package_name}"));
                    op.cargo_cmd(
                        context,
                        &[
                            "--package",
                            package_name,
                            "--all-targets",
                            "--no-default-features",
                        ],
                    )
                    .run()?;
                }
            }

            Features::Powerset => {
                // Note: this skips the wasm and fuzz workspaces.
                // Those currently have no feature combinations to test.
                for package in &context.main_metadata.workspace_packages() {
                    // TODO: This could be more efficient if it looked at feature dependencies
                    // and skipped equivalent sets.
                    for feature_set in itertools::Itertools::powerset(
                        package.features.keys().map(String::as_str).filter(|&feature_name| {
                            feature_name != "default" // should not enable anything itself
                                 && feature_name != "_special_testing" // not for public use, so we care less if it breaks funny
                        }),
                    ) {
                        let package_name: &str = &package.name;
                        let feature_set_commas: String = feature_set.join(",");

                        let _t = context.capture_time(format!(
                            "{op:?} --package={package_name} --features={feature_set_commas}"
                        ));
                        op.cargo_cmd(
                            context,
                            &[
                                &format!("--package={package_name}"),
                                "--all-targets",
                                "--no-default-features",
                                &format!("--features={feature_set_commas}"),
                            ],
                        )
                        .run()?;
                    }
                }
            }
        }
    }

    // Run wasm tests.
    if context.scope.includes_main_workspace() {
        if let Some(browser_arg) = context.browser.to_wasm_pack_argument() {
            let _t = context.capture_time(format!("{op:?} all-is-cubes-wasm (browser)"));
            match op {
                TestOrCheck::Test => {
                    // TODO: option to run tests on *all* available browsers.
                    cmd!(context.sh, "wasm-pack test --headless")
                        .arg(browser_arg)
                        .arg("all-is-cubes-wasm/")
                        .run()?;
                }
                TestOrCheck::BuildTests | TestOrCheck::Lint | TestOrCheck::Check => {
                    let _pushd = context.sh.push_dir("all-is-cubes-wasm");
                    // Build the tests that `wasm-pack test` will test.
                    op.cargo_cmd(context, &[TARGET_WASM]).run()?;
                }
            }
        } else {
            eprintln!("[xtask] note: skipping browser tests due to configuration");
        }
    }

    // Check everything else in the workspace, so non-test targets are checked for compile errors.
    // TODO: may be redundant now
    if context.scope.includes_main_workspace() {
        let _t = context.capture_time("check --all-targets");
        context
            .cargo()
            .arg(op.non_build_check_subcmd())
            .args(context.cargo_build_args())
            .arg("--all-targets")
            .run()?;
    }

    // Check fuzz targets that are not in the main workspace
    if context.scope.includes_fuzz_workspace() {
        let _t = context.capture_time("check fuzz");
        let _pushd = context.sh.push_dir("fuzz");
        context
            .cargo()
            .arg(op.non_build_check_subcmd())
            .args(context.cargo_build_args())
            .run()?;
    }

    Ok(())
}

fn build_documentation(context: &Context<'_>) -> Result<(), ActionError> {
    let _t = context.capture_time("doc");
    context
        .cargo()
        .arg("doc")
        .arg("--config=build.warnings='deny'")
        .args(context.cargo_build_args())
        .run()?;
    Ok(())
}

fn measure_binary_sizes(context: &Context<'_>) -> Result<(), ActionError> {
    fn measure(relative_path: &str) -> Result<(), ActionError> {
        let path = PROJECT_DIR.join(relative_path);
        let size = fs::metadata(&path)?.len();
        let name = path.file_name().unwrap();
        println!(
            "{name:<30} {st} B",
            name = name.display(),
            st = WithCommas(size)
        );
        Ok(())
    }

    // Build
    context
        .cargo()
        .quiet()
        .args([
            "build",
            "--release",
            "--bin=all-is-cubes",
            "--bin=aic-server",
        ])
        .args(context.cargo_build_args())
        .run()?;
    build_web(context, Profile::Release)?;

    // Print
    measure("target/release/all-is-cubes")?;
    measure("target/release/aic-server")?;
    measure("all-is-cubes-wasm/target/wasm-pack-release/all_is_cubes_wasm_bg.wasm")?;

    Ok(())
}

#[allow(clippy::unnecessary_wraps)]
fn ensure_wasm_tools_installed(context: &Context<'_>) -> Result<(), ActionError> {
    assert!(context.scope.includes_main_workspace());

    // TODO: check that wasm-pack is installed

    Ok(())
}

fn generate_wasm_licenses_file(context: &Context<'_>) -> Result<(), ActionError> {
    let web_ws_path = PROJECT_DIR.join("all-is-cubes-wasm");
    let license_html_path = PROJECT_DIR.join("all-is-cubes-wasm/static/third-party-licenses.html");
    let license_template_path = PROJECT_DIR.join("tools/about.hbs");
    if newer_than(
        [&web_ws_path.join("Cargo.lock"), &license_template_path],
        [&license_html_path],
    ) {
        let _t = context.capture_time("cargo about generate");
        // TODO: also ensure cargo-about is installed and has at least the expected version
        context
            .cargo()
            .args([
                "about",
                "generate",
                "--fail",
                "--config",
                PROJECT_DIR.join("tools/about.toml").to_str().unwrap(),
                license_template_path.to_str().unwrap(),
                "-o",
                license_html_path.to_str().unwrap(),
                "--manifest-path",
                web_ws_path.join("Cargo.toml").to_str().unwrap(),
            ])
            .run()?;
    }

    Ok(())
}

/// Path to the main All is Cubes project/repository directory.
///
/// (In the typical case, this will be equal to the current directory.)
static PROJECT_DIR: LazyLock<PathBuf> = LazyLock::new(|| {
    let mut path = PathBuf::from(
        std::env::var_os("CARGO_MANIFEST_DIR")
            .expect("CARGO_MANIFEST_DIR environment variable not set"),
    );
    // Sanity check
    assert!(path.is_absolute());
    assert!(
        path.ends_with("tools/xtask"),
        "CARGO_MANIFEST_DIR unexpectedly did not end with “tools/xtask”, but was {}",
        path.display()
    );
    // Since we are the xtask binary, we'll be given the path to the xtask package.
    // Pop `tools/xtask` to become the path to the main project directory.
    path.pop();
    path.pop();
    path
});

/// Print the Git state, as a reminder of what the command was run on, to stderr.
fn print_revision(context: &Context<'_>, force: bool) {
    if context.cargo_quiet && !force {
        // TODO: use separate flag for this than cargo_quiet? or unify them all?
        return;
    }

    // Print branch and commit.
    match std::process::Command::new("git")
        .current_dir(&*PROJECT_DIR)
        .args([
            "log",
            "-1",               // only most recent commit
            "--pretty=oneline", // single-line format
            "--decorate",       // show branch/tag names
            "--abbrev-commit",  // abbreviated commit ID
        ])
        .stdout(io::stderr()) // redirect stdout to stderr
        .status()
    {
        Err(spawn_error) => eprintln!("[Failed to fetch git log: {spawn_error}]"),
        Ok(_status) => {
            // ignore exit status; if it's a failure it will presumably have printed something
        }
    }

    // Print uncommitted changes.
    match std::process::Command::new("git")
        .current_dir(&*PROJECT_DIR)
        .args(["status", "--short"])
        .stdout(io::stderr()) // redirect stdout to stderr
        .status()
    {
        Err(spawn_error) => eprintln!("[Failed to fetch git status: {spawn_error}]"),
        Ok(_status) => {
            // ignore exit status; if it's a failure it will presumably have printed something
        }
    }
}
