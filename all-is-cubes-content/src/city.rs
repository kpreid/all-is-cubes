//! A space with miscellaneous demonstrations/tests of functionality.
//! The individual buildings/exhibits are defined in [`DEMO_CITY_EXHIBITS`].

use alloc::format;
use alloc::sync::Arc;
use alloc::vec;
use alloc::vec::Vec;
use core::iter;

use itertools::Itertools as _;
use noise_functions::Noise as _;
use rand::{RngExt as _, SeedableRng as _};

/// Acts as polyfill for float methods
#[cfg(not(feature = "std"))]
#[allow(unused_imports)]
use num_traits::float::Float as _;

use all_is_cubes::arcstr::literal;
use all_is_cubes::block::{self, AIR, Resolution::*};
use all_is_cubes::character::Spawn;
use all_is_cubes::content::palette;
use all_is_cubes::euclid::{Point2D, vec3};
use all_is_cubes::inv::{Slot, Tool};
use all_is_cubes::linking::{BlockProvider, InGenError};
use all_is_cubes::math::{
    Cube, Face, FaceMap, FreeCoordinate, GridAab, GridCoordinate, GridRotation, GridSize,
    GridSizeCoord, GridVector, Gridgid, VectorOps, rgba_const,
};
use all_is_cubes::op::Operation;
use all_is_cubes::space::{self, LightPhysics, Space, SpacePhysics};
use all_is_cubes::text;
use all_is_cubes::time::Instant;
use all_is_cubes::transaction::{self, Transaction};
use all_is_cubes::universe::{self, ReadTicket, Universe, UniverseTransaction};
use all_is_cubes::util::YieldProgress;
use all_is_cubes_ui::vui::Layoutable as _;
use all_is_cubes_ui::{logo::logo_text, vui, vui::widgets};

use crate::alg::{NoiseExt as _, space_to_space_copy, walk};
use crate::landscape;
use crate::{DemoBlocks, LandscapeBlocks, clouds::clouds};
use crate::{LandscapeBlocksAndVariants, TemplateParameters};

mod exhibit;
use exhibit::{Context, Exhibit, Placement};
mod exhibits;
use exhibits::DEMO_CITY_EXHIBITS;

#[optimize(size)]
pub(crate) async fn demo_city(
    universe: &mut Universe,
    mut progress: YieldProgress,
    params: TemplateParameters,
) -> Result<Space, InGenError> {
    let start_city_time = Instant::now();

    // Also install blocks some exhibits want.
    // We do this once so that if multiple exhibits end up wanting them there are no conflicts.
    // TODO: We want a "module loading" system that allows expressing dependencies.
    let mut install_txn = UniverseTransaction::default();
    let widget_theme_progress = progress.start_and_cut(0.05, "WidgetTheme").await;
    let widget_theme = widgets::WidgetTheme::new(
        universe.read_ticket(),
        &mut install_txn,
        widget_theme_progress,
    )
    .await
    .unwrap();
    let ui_blocks_progress = progress.start_and_cut(0.05, "UiBlocks").await;
    vui::blocks::UiBlocks::new(&mut install_txn, ui_blocks_progress)
        .await?
        .install(universe.read_ticket(), &mut install_txn)?;
    let icons_blocks_progress = progress.start_and_cut(0.05, "Icons").await;
    all_is_cubes::inv::Icons::new(&mut install_txn, icons_blocks_progress)
        .await
        .install(universe.read_ticket(), &mut install_txn)
        .unwrap();
    install_txn.execute(universe, (), &mut transaction::no_outputs)?;

    let mut state = State::new(universe, params)?;

    // Generate basic terrain we carve everything else into.
    state.place_terrain()?;
    progress.progress(0.3).await;

    // Roads and lamps
    state.space.mutate(state.universe.read_ticket(), |m| {
        place_roads_and_tunnels(m, &state.demo_blocks, &state.planner)
    })?;
    progress.progress(0.4).await;

    // TODO: Integrate logging and YieldProgress
    let blank_landscape_time = Instant::now();
    log::trace!(
        "Blank landscape took {:.3} s",
        blank_landscape_time.saturating_duration_since(start_city_time).as_secs_f32()
    );

    // Clouds
    // TODO: Enable this after improving the performance of rendering transparent/volume meshes
    if false {
        let cloud_thickness = 3;
        let sky_height = state.space.bounds().upper_bounds().y;
        state.space.mutate(state.universe.read_ticket(), |m| {
            clouds(
                state.planner.y_range(sky_height - cloud_thickness, sky_height),
                m,
                0.1,
            )
        })?;
    }

    let [exhibits_progress, mut final_progress] = progress.split(0.8);

    state.place_logo()?;

    // Exhibits
    place_exhibits_in_city(
        exhibits_progress,
        state.universe,
        &widget_theme,
        &mut state.planner,
        &mut state.space,
    )
    .await?;

    state.place_lampposts()?;

    final_progress.progress(0.0).await;

    // Sprinkle some trees around in the remaining space.
    state.plant_trees(final_progress.start_and_cut(0.5, "Trees").await).await?;

    // Enable light computation
    state.space.set_physics({
        let mut p = state.space.physics().clone();
        p.light = SpacePhysics::default().light;
        p
    });
    final_progress.finish().await;

    Ok(state.space)
}

type ExhibitResult = Result<(Space, UniverseTransaction, core::time::Duration), InGenError>;

/// In-progress state of a `demo_city()` build, separated out from the `async`.
///
/// rustc has some sub-optimal handling of `async` functions and blocks, so
/// separating out code and variables that don't need to interact with the asyncness helps
/// keep the compiled code size, and in-memory size of the `Future`s, smaller.
struct State<'u> {
    params: TemplateParameters,
    universe: &'u mut Universe,
    space: Space,
    planner: CityPlanner,
    demo_blocks: BlockProvider<DemoBlocks>,
    landscape_blocks: BlockProvider<LandscapeBlocksAndVariants>,
}

impl<'u> State<'u> {
    #[optimize(size)]
    fn new(universe: &'u mut Universe, params: TemplateParameters) -> Result<Self, InGenError> {
        let landscape_blocks =
            landscape::create_landscape_blocks_and_variants(
                &BlockProvider::<LandscapeBlocks>::using(universe)?,
            );
        let demo_blocks = BlockProvider::<DemoBlocks>::using(universe)?;

        let bounds = {
            let sky_height = 30;
            let ground_depth = 30;
            let space_size = params
                .size
                .expect("demo_city must have a size")
                .map(|size| i32::try_from(size).unwrap_or(i32::MAX));

            GridAab::from_lower_upper(
                [-space_size.width / 2, -ground_depth, -space_size.depth / 2],
                [space_size.width / 2, sky_height, space_size.depth / 2],
            )
        };

        let planner = CityPlanner::new(bounds);

        let space = Space::builder(bounds)
            .sky(landscape::sky_with_grass(palette::DAY_SKY_COLOR))
            .light_physics(LightPhysics::None) // disable until we are done with bulk updates
            .spawn(Self::spawn(bounds, &demo_blocks, &landscape_blocks))
            .build();

        Ok(Self {
            params,
            universe,
            space,
            planner,
            demo_blocks,
            landscape_blocks,
        })
    }

    fn terrain_height_function(
        &self,
    ) -> impl Fn(Point2D<GridCoordinate, Cube>) -> (GridCoordinate, ()) + use<> {
        let start_terrain_radius = FreeCoordinate::from(self.planner.city_radius) - 2.5;
        let terrain_noise_fn = noise_functions::OpenSimplex2.seed(0x2e24bb62).frequency(0.05);
        let distance_to_landscape_quadrant = FreeCoordinate::from(-CityPlanner::PLOT_FRONT_RADIUS);

        move |xz_cube| {
            let free_xz = xz_cube.to_f64();
            let r = free_xz.to_vector().length();

            // increases from zero when we are far from all of the city
            let radial_scale = ((r - start_terrain_radius) * 0.3)
                .max(0.0) // make area < start_terrain_radius flat
                .powf(1.5) // then ramp upward
                .min(16.0); // to a limit

            // increases from zero when we are in the quadrant that has landscape
            // instead of exhibits
            let landscape_region_scale = ((distance_to_landscape_quadrant - free_xz.x)
                .min(distance_to_landscape_quadrant - free_xz.y)
                .max(0.0)
                * 0.3)
                .powf(2.0)
                .min(8.0);

            // determines how much noise we use
            let scale = radial_scale.max(landscape_region_scale);
            let noise_value = terrain_noise_fn.at_cube(Cube::new(xz_cube.x, 0, xz_cube.y));

            // adding radial_scale creates surrounding wall of mountains
            let output =
                1 + (scale * f64::from(noise_value) * 0.5 + radial_scale).round() as GridCoordinate;

            (output, ())
        }
    }

    #[inline(never)]
    #[optimize(size)]
    fn place_terrain(&mut self) -> Result<(), InGenError> {
        let height_function = self.terrain_height_function();
        self.space.mutate(self.universe.read_ticket(), |m| {
            landscape::fill_with_height_function(
                m,
                self.planner.space_bounds,
                height_function,
                landscape::grass_covered_stone_terrain_function(&self.landscape_blocks),
            )
        })?;

        self.planner.occupied_plots.push(self.planner.landscape_region());

        Ok(())
    }

    #[inline(never)]
    #[optimize(size)]
    fn place_logo(&mut self) -> Result<(), InGenError> {
        let widget = vui::leaf_widget(logo_text());
        let r = self.planner.city_radius;
        let lower_y = 13;
        let lower_z = -r * 8 / 10;
        let height = widget.requirements().minimum.height.cast_signed();
        let logo_location = GridAab::from_lower_upper(
            [-r, lower_y, lower_z],
            [r + 1, lower_y + height, lower_z + 2],
        );

        self.space
            .bounds()
            .abut(Face::NZ, -3)
            .unwrap()
            .abut(Face::PY, -(self.space.bounds().upper_bounds().y - 12))
            .unwrap();
        vui::install_widgets(
            vui::LayoutGrant::new(logo_location),
            &widget,
            self.universe.read_ticket(),
        )?
        .execute(
            &mut self.space,
            self.universe.read_ticket(),
            &mut transaction::no_outputs,
        )?;
        self.planner.occupied_plots.push(logo_location);
        Ok(())
    }

    #[optimize(size)]
    async fn plant_trees(&mut self, progress: YieldProgress) -> Result<(), InGenError> {
        // TODO: This routine can't place trees in `landscape_region()` but it should be able to.
        // Extend the planner to distinguish different kinds of obstruction.

        let mut rng = rand_xoshiro::Xoshiro256Plus::seed_from_u64(self.params.seed.unwrap_or(0));
        let possible_tree_origins: GridAab = self.planner.y_range(1, 2);
        let terrain_height_function = self.terrain_height_function();

        // won't get this many trees, because some will be blocked
        let attempts = 60;

        for progress in progress.split_evenly(attempts) {
            let mut tree_origin = possible_tree_origins.random_cube(&mut rng).unwrap();
            // compensate for terrain even though the planner doesn't
            tree_origin.y = terrain_height_function(tree_origin.lower_bounds().xz()).0;

            let height = rng.random_range(core::ops::Range::from(1..8));
            let tree_bounds = GridAab::single_cube(tree_origin).expand(FaceMap {
                nx: height / 3,
                ny: 0,
                nz: height / 3,
                px: height / 3,
                py: height - 1,
                pz: height / 3,
            });
            if self.space.bounds().contains_box(tree_bounds)
                && !self.planner.is_occupied(tree_bounds)
            {
                crate::tree::make_tree(
                    &self.landscape_blocks.subset(LandscapeBlocksAndVariants::Base),
                    &mut rng,
                    tree_origin,
                    tree_bounds,
                )
                .execute(
                    &mut self.space,
                    self.universe.read_ticket(),
                    &mut transaction::no_outputs,
                )?;
            }
            progress.finish().await;
        }
        Ok(())
    }

    fn place_lampposts(&mut self) -> Result<(), InGenError> {
        let bounds = self.planner.space_bounds;
        let lamp_spacing = 20;
        self.space.mutate(self.universe.read_ticket(), |m| {
            'directions: for direction in CityPlanner::ROAD_DIRECTIONS {
                let perpendicular: GridVector =
                    Face::PY.clockwise().transform(direction).normal_vector();
                for distance in (CityPlanner::LAMP_POSITION_RADIUS..self.planner.city_radius)
                    .into_iter()
                    .step_by(lamp_spacing)
                {
                    for side_of_road in [-1, 1] {
                        let globe_cube = Cube::new(0, 4, 0)
                            + direction.vector(distance)
                            + perpendicular * (side_of_road * CityPlanner::LAMP_POSITION_RADIUS);
                        if !bounds.contains_cube(globe_cube) {
                            continue 'directions;
                        }

                        let Some(base_cube) = self.planner.find_cube_near(
                            globe_cube - GridVector::new(0, 3, 0),
                            &[direction, direction.opposite()],
                        ) else {
                            continue;
                        };
                        place_lamppost(base_cube, globe_cube, m, &self.demo_blocks)?;
                    }
                }
            }
            Ok(())
        })
    }

    fn spawn(
        bounds: GridAab,
        demo_blocks: &BlockProvider<DemoBlocks>,
        landscape_blocks: &BlockProvider<LandscapeBlocksAndVariants>,
    ) -> Spawn {
        let mut spawn = Spawn::default_for_new_space(bounds);
        spawn.set_bounds(GridAab::from_lower_upper(
            [-CityPlanner::ROAD_RADIUS, 1, 0],
            [CityPlanner::ROAD_RADIUS + 1, bounds.upper_bounds().y, 17],
        ));
        //spawn.set_eye_position(bounds.center() + Vector3::new(0.5, 2.91, 8.5));
        // Initial inventory contents. TODO: Make a better list.
        let mut inventory: Vec<Slot> = Vec::new();
        inventory.extend(
            [
                Tool::RemoveBlock { keep: true },
                Tool::Activate,
                Tool::Jetpack { active: false },
            ]
            .into_iter()
            .map(Slot::from),
        );
        inventory.extend(demo_tools(demo_blocks));
        for block in [
            &landscape_blocks[LandscapeBlocksAndVariants::Base(LandscapeBlocks::Stone)],
            &demo_blocks[DemoBlocks::Lamp(true)],
        ] {
            inventory.push(Slot::stack(40, Tool::Block(block.clone())));
        }
        inventory.push(Slot::stack(
            1,
            Tool::InfiniteBlocks(demo_blocks[DemoBlocks::Explosion(-10)].clone()),
        ));
        spawn.set_inventory(inventory);
        spawn
    }
}

#[optimize(size)]
fn demo_tools(demo_blocks: &BlockProvider<DemoBlocks>) -> impl IntoIterator<Item = Slot> {
    [
        // Moves blocks away or towards the clicked face.
        Tool::Custom {
            op: {
                let direction = Face::NZ;
                let resolution = R16;
                let velocity = 1;
                Operation::Alt(
                    [
                        Operation::StartMove(block::Move::new(direction, resolution, 0, velocity)),
                        Operation::StartMove(block::Move::new(
                            direction.opposite(),
                            resolution,
                            0,
                            velocity,
                        )),
                    ]
                    .into(),
                )
            },
            icon: demo_blocks[DemoBlocks::PushPull].clone(),
            rotation_rule: block::RotationPlacementRule::Attach { by: Face::NZ },
        },
        // Rotates blocks in-place.
        Tool::Custom {
            op: Operation::AddModifiers([block::Modifier::Rotate(Face::PZ.clockwise())].into()),
            // TODO: draw an icon
            icon: block::Block::builder()
                .color(rgba_const!(0.0, 0.5, 0.0, 1.0))
                .display_name("Rotate Block")
                .build(),
            rotation_rule: block::RotationPlacementRule::Attach { by: Face::NZ },
        },
    ]
    .map(Slot::from)
}

#[optimize(size)]
async fn place_exhibits_in_city(
    progress: YieldProgress,
    universe: &mut Universe,
    widget_theme: &widgets::WidgetTheme,
    planner: &mut CityPlanner,
    space: &mut Space,
) -> Result<(), InGenError> {
    let demo_blocks = BlockProvider::<DemoBlocks>::using(universe)?;

    // TODO: We would like to compute these exhibits in parallel; making that happen requires
    // concurrency support from `YieldProgress` and getting an `Executor` plumbed in here.
    // We currently separate generation and placement into two phases as a preliminary step
    // in that direction; placement always has to be sequential since it mutates the planner and
    // universe.

    let [mut generation_progress, mut placement_progress] = progress.split(0.75);
    generation_progress.set_label("Generating exhibits");
    placement_progress.set_label("Placing exhibits");

    let mut generated_exhibits: Vec<(&Exhibit, ExhibitResult)> = Vec::new();
    for (exhibit, mut exhibit_progress) in DEMO_CITY_EXHIBITS
        .iter()
        .zip(generation_progress.split_evenly(DEMO_CITY_EXHIBITS.len()))
    {
        exhibit_progress.set_label(format!("Exhibit “{name}”", name = exhibit.name));
        exhibit_progress.progress(0.0).await;

        let ctx = Context {
            exhibit,
            universe,
            widget_theme,
        };

        // Execute the exhibit factory function.
        let start_exhibit_time = Instant::now();
        let result = (exhibit.factory)(ctx);
        let gen_duration = Instant::now().saturating_duration_since(start_exhibit_time);

        exhibit_progress.finish().await;
        generated_exhibits.push((
            exhibit,
            match result {
                Ok((exhibit_space, exhibit_transaction)) => {
                    Ok((exhibit_space, exhibit_transaction, gen_duration))
                }
                Err(error) => Err(error),
            },
        ));
    }

    for ((exhibit, result), mut placement_progress) in generated_exhibits
        .into_iter()
        .zip(placement_progress.split_evenly(DEMO_CITY_EXHIBITS.len()))
    {
        placement_progress.set_label(format!("Placing “{name}”", name = exhibit.name));
        placement_progress.progress(0.0).await;

        // This function is separate in order to reduce the complexity of the async part of
        // the code, which makes the compiler's job easier and avoids generating large futures.
        place_one_exhibit(universe, &demo_blocks, planner, space, exhibit, result)?;

        placement_progress.finish().await;
    }

    Ok(())
}

#[optimize(size)]
fn place_one_exhibit(
    universe: &mut Universe,
    demo_blocks: &BlockProvider<DemoBlocks>,
    planner: &mut CityPlanner,
    space: &mut Space,
    exhibit: &Exhibit,
    result: ExhibitResult,
) -> Result<(), InGenError> {
    // TODO: Turn all of these error logs into returning an error,
    // then handle those errors by posting them as signs in the world.

    use DemoBlocks::*;

    let (exhibit_space, exhibit_transaction, factory_time) = match result {
        Ok(parts) => parts,
        Err(error) => {
            // TODO: put the error on a sign in place of the exhibit
            log::error!(
                "Exhibit generation failure.\nExhibit: {name}\nError: {error}",
                name = exhibit.name,
                error = all_is_cubes::util::ErrorChain(&error),
            );
            return Ok(());
        }
    };

    let start_placement_time = Instant::now();

    // Amount by which the exhibit's own size is expanded to form walls and empty space
    // for displaying it and allowing players to move around it.
    let enclosure_thickness = match exhibit.placement {
        Placement::Surface | Placement::SurfaceWithBackWall => FaceMap::splat(1),
        // Underground exhibits get no enclosure; they are expected to play nicely with being
        // buried in stone except for the entranceway.
        Placement::Underground => FaceMap::splat(0),
    };

    // Now that we know the size of the exhibit, find a place for it that fits its bounds.
    let exhibit_footprint = exhibit_space.bounds();
    let enclosure_footprint = exhibit_footprint.expand(enclosure_thickness);

    let Some(plot_transform) = planner.find_plot(enclosure_footprint, exhibit.placement) else {
        log::error!(
            "Out of city space! Could not place {name:?} of size {size:?}",
            name = exhibit.name,
            size = enclosure_footprint.size(),
        );
        return Ok(());
    };
    let plot = exhibit_footprint.transform(plot_transform).unwrap();
    let enclosure_at_plot = enclosure_footprint.transform(plot_transform).unwrap();
    let front_face = plot_transform.rotation.transform(Face::PZ);

    // Prepare exhibit info content
    let info_voxels_widget: vui::WidgetTree = {
        let info_resolution = R64;
        let exhibit_info_space = draw_exhibit_info(universe.read_ticket(), exhibit)?; // TODO: on failure, place an error marker and continue ... or at least produce a GenError for context

        // Enforce maximum width (TODO: this should be done inside draw_exhibit_info instead)
        let bounds_for_info_voxels = GridAab::from_lower_size(
            exhibit_info_space.bounds().lower_bounds(),
            GridSize {
                width: exhibit_info_space
                    .bounds()
                    .size()
                    .width
                    .min(enclosure_footprint.size().width * u32::from(info_resolution)),
                ..exhibit_info_space.bounds().size()
            },
        );

        Arc::new(vui::LayoutTree::Stack {
            direction: Face::PZ,
            children: vec![
                match exhibit.placement {
                    Placement::Surface | Placement::SurfaceWithBackWall => {
                        vui::leaf_widget(widgets::Frame::with_block(demo_blocks[Signboard].clone()))
                    }
                    Placement::Underground => vui::LayoutTree::empty(),
                },
                vui::leaf_widget(Arc::new(widgets::Voxels::new(
                    bounds_for_info_voxels,
                    universe.insert_anonymous(exhibit_info_space),
                    info_resolution,
                    [block::SetAttribute::DisplayName(literal!("Exhibit Name")).into()],
                ))),
            ],
        })
    };

    space.mutate(universe.read_ticket(), |m| {
        // Create enclosure, with a block replacing all ground blocks 1 block around,
        // and everything else cleared
        let enclosure_upper = GridAab::from_lower_upper(
            [
                enclosure_at_plot.lower_bounds().x,
                // max()ing handles the case where the plot is floating but should still
                // have enclosure floor
                exhibit.placement.floor().max(plot.lower_bounds().y),
                enclosure_at_plot.lower_bounds().z,
            ],
            enclosure_at_plot.upper_bounds(),
        )
        .shrink(FaceMap::splat(0).with(
            front_face.opposite(),
            match exhibit.placement {
                Placement::Surface => 0,
                // if back wall requested, don't erase it
                Placement::SurfaceWithBackWall => 1,
                Placement::Underground => 0,
            },
        ))
        .unwrap();
        m.fill_uniform(enclosure_at_plot, &demo_blocks[ExhibitBackground])?;
        m.fill_uniform(enclosure_upper, &AIR)?;

        // Cut an "entranceway" into the curb and grass, or corridor wall underground
        let entranceway_height = 2; // TODO: let exhibit customize
        {
            // Compute the surface that needs to be clear for walking
            let entrance_plane = enclosure_upper
                .shrink(FaceMap {
                    // don't alter y
                    ny: 0,
                    py: 0,
                    ..enclosure_thickness
                })
                .unwrap()
                .abut(Face::NY, 0)
                .unwrap()
                .abut(front_face, enclosure_thickness.pz.cast_signed()) // re-add enclosure bounds
                .unwrap()
                .abut(
                    front_face,
                    CityPlanner::PLOT_FRONT_RADIUS - CityPlanner::ROAD_RADIUS + 1,
                )
                .unwrap();

            if let Placement::Surface = exhibit.placement {
                let walkway = entrance_plane.abut(Face::NY, 1).unwrap();
                m.fill_uniform(walkway, &demo_blocks[Road])?;
            }

            let walking_volume = entrance_plane.abut(Face::PY, entranceway_height).unwrap();
            m.fill_uniform(walking_volume, &AIR)?;

            planner.occupied_plots.push(walking_volume);
        }

        // Draw exhibit info
        {
            // Install the signboard-and-text widgets in a space.
            let info_sign_space = info_voxels_widget
                .to_space(
                    universe.read_ticket(),
                    space::Builder::default().physics(SpacePhysics::DEFAULT_FOR_BLOCK),
                    vui::Gravity::new(vui::Align::Center, vui::Align::Center, vui::Align::Low),
                )
                .unwrap();

            let sign_position_in_plot_coordinates = match exhibit.placement {
                Placement::Surface | Placement::SurfaceWithBackWall => GridVector::new(
                    // extending right from left edge
                    enclosure_footprint.lower_bounds().x,
                    // at ground level
                    0,
                    // minus 1 to put the Signboard blocks sitting on the enclosure blocks
                    enclosure_footprint.upper_bounds().z - 1,
                ),
                Placement::Underground => GridVector::new(
                    // centered horizontally
                    enclosure_footprint.lower_bounds().x
                        + i32::try_from(
                            (enclosure_footprint.size().width
                                - info_sign_space.bounds().size().width)
                                / 2,
                        )
                        .unwrap(),
                    // at above-the-entrance level
                    entranceway_height,
                    // on the surface of the corridor wall -- TODO: We don't actually know fundamentally that the corridor
                    enclosure_footprint.upper_bounds().z + 1,
                ),
            };
            let sign_transform =
                plot_transform * Gridgid::from_translation(sign_position_in_plot_coordinates);

            // Copy the signboard into the main space.
            // (TODO: We do this indirection because the widget system does not currently
            // support arbitrary rotation of widget trees, but that is wanted.)
            space_to_space_copy(
                &info_sign_space,
                info_sign_space.bounds(),
                m,
                sign_transform,
            )?;

            // Mark sign space as occupied
            planner
                .occupied_plots
                .push(info_sign_space.bounds().transform(sign_transform).unwrap());
        }

        Ok::<(), InGenError>(()) // end of mutate() closure
    })?;

    // As the last step before we actually copy the exhibit into the city,
    // execute its transaction.
    match exhibit_transaction.execute(universe, (), &mut transaction::no_outputs) {
        Ok(()) => {}
        Err(error) => {
            // TODO: put the error on a sign in place of the exhibit
            log::error!(
                "Exhibit transaction failure.\nExhibit: {name}\nError: {error}",
                name = exhibit.name,
                error = all_is_cubes::util::ErrorChain(&error),
            );
            return Ok(());
        }
    }

    // Place exhibit content
    // TODO: on failure, place an error marker and continue
    space.mutate(universe.read_ticket(), |m| {
        space_to_space_copy(&exhibit_space, exhibit_footprint, m, plot_transform)
    })?;

    // Log build time
    let placement_time = Instant::now().saturating_duration_since(start_placement_time);
    log::trace!(
        "{:?} took {:.3} s",
        exhibit.name,
        (factory_time + placement_time).as_secs_f32()
    );

    Ok(())
}

#[optimize(size)]
fn place_roads_and_tunnels(
    m: &mut space::Mutation<'_, '_>,
    demo_blocks: &BlockProvider<DemoBlocks>,
    planner: &CityPlanner,
) -> Result<(), InGenError> {
    use DemoBlocks::*;

    let crate_pile_noise_fn =
        noise_functions::OpenSimplex2.add_seed(0x2e24bb93).frequency(0.2).mul(4.0);

    for face in CityPlanner::ROAD_DIRECTIONS {
        let perpendicular: GridVector = Face::PY.clockwise().transform(face).normal_vector();
        let road_aligned_rotation = GridRotation::from_to(Face::NZ, face, Face::PY).unwrap();
        let other_side_of_road =
            GridRotation::from_basis([Face::NX, Face::PY, Face::NZ]) * road_aligned_rotation;
        let rotations = [other_side_of_road, road_aligned_rotation];
        let raycaster = all_is_cubes::raycast::AaRay::new(Cube::ORIGIN, face.into())
            .cast()
            .within(m.bounds(), false);
        let curb_y = vec3(0, 1, 0);
        for (i, step) in iter::zip(0i32.., raycaster) {
            let cube = step.cube_ahead();
            let road_not_ended = i < planner.city_radius;

            if road_not_ended {
                // Road surface
                for p in -CityPlanner::ROAD_RADIUS..=CityPlanner::ROAD_RADIUS {
                    m.set(cube + perpendicular * p, &demo_blocks[Road])?;
                }
                // Delete grass (but narrowly so as not to delete previously placed curbs)
                // TODO: Perhaps a local rule "delete grass that is on road" would work better?
                let clear_radius = CityPlanner::ROAD_RADIUS - 1;
                for p in -clear_radius..=clear_radius {
                    m.set(cube + perpendicular * p + vec3(0, 1, 0), &AIR)?;
                }

                // Curbs
                if i >= CityPlanner::ROAD_RADIUS {
                    for (side, p) in [
                        (1, -CityPlanner::ROAD_RADIUS),
                        (0, CityPlanner::ROAD_RADIUS),
                    ] {
                        let position = cube + perpendicular * p + curb_y;

                        // Place curb and combine it with other curb blocks .
                        let mut to_compose_with = m[position].clone();
                        // TODO: .unspecialize() is a maybe expensive way to make this test, and
                        // this isn't the first time this has come up. Benchmark a "block view"
                        // to cheaply filter out modifiers.
                        if to_compose_with.clone().unspecialize() != [demo_blocks[Curb].clone()] {
                            to_compose_with = AIR;
                        }
                        m.set(
                            position,
                            block::Composite::new(
                                demo_blocks[Curb].clone().rotate(rotations[side]),
                                block::CompositeOperator::In,
                            )
                            .with_disassemblable()
                            .compose_or_replace(to_compose_with),
                        )?;
                    }
                }
            }

            // Dig underground passages (don't stop when the road does)
            for p in -CityPlanner::ROAD_RADIUS..=CityPlanner::ROAD_RADIUS {
                for y in CityPlanner::UNDERGROUND_FLOOR_Y..0 {
                    m.set(cube + perpendicular * p + vec3(0, y, 0), &AIR)?;
                }
            }

            // Underground lighting
            if (i - CityPlanner::LAMP_POSITION_RADIUS).rem_euclid(7) == 0 {
                // Underground lamps
                for (side, &p) in
                    [-CityPlanner::ROAD_RADIUS, CityPlanner::ROAD_RADIUS].iter().enumerate()
                {
                    m.set(
                        cube + GridVector::new(0, -2, 0) + perpendicular * p,
                        demo_blocks[Sconce(true)]
                            .clone()
                            .rotate(Face::PY.clockwise() * rotations[side]),
                    )?;
                }
            }

            // Underground piles of crates.
            // Some of these will be later erased by exhibit entrances.
            if i > CityPlanner::ROAD_RADIUS {
                for (_side, p) in [
                    (1, -CityPlanner::ROAD_RADIUS),
                    (0, CityPlanner::ROAD_RADIUS),
                ] {
                    let bottom_cube =
                        cube + perpendicular * p + vec3(0, CityPlanner::UNDERGROUND_FLOOR_Y, 0);
                    let ccf = crate_pile_noise_fn.at_cube(bottom_cube);
                    let crate_count = (ccf as i32).clamp(0, 6);

                    for iy in 0..crate_count {
                        m.set(bottom_cube + vec3(0, iy, 0), &demo_blocks[Crate])?;
                    }
                }
            }
        }
    }

    Ok(())
}

#[optimize(size)]
fn place_lamppost(
    base_position: Cube,
    mut globe_position: Cube,
    m: &mut space::Mutation<'_, '_>,
    demo_blocks: &BlockProvider<DemoBlocks>,
) -> Result<(), InGenError> {
    use DemoBlocks::*;

    fn rot_py_to(to: Face) -> GridRotation {
        // TODO: make it possible to express this more elegantly
        // "rotate A to B by the shortest path possible, and if it is 180º then prefer this axis of rotation"
        GridRotation::from_to(Face::PY, to, Face::PX)
            .or_else(|| GridRotation::from_to(Face::PY, to, Face::PZ))
            .unwrap()
    }

    if (globe_position - base_position).xz().square_length() == 1 {
        // We don’t have a block for hanging a globe to the side by exactly one cube,
        // so fudge the globe position instead.
        globe_position.x = base_position.x;
        globe_position.z = base_position.z;
    }

    m.set(base_position, &demo_blocks[LamppostBase])?;

    // TODO: if walk() returned both backwards and forwards faces, we would not need to use
    // tuple_windows().
    for (step1, step2) in walk(base_position, globe_position).tuple_windows() {
        let prev_dir: Face = step1.face.try_into().unwrap();
        let this_cube = step2.cube;
        let Some(next_dir): Option<Face> = step2.face.try_into().ok() else {
            // skip the last cube in the walk, which is the globe (easier to not handle specially)
            break;
        };
        let next_cube = step2.adjacent();

        let block = if next_cube == globe_position {
            demo_blocks[LamppostTop].clone().rotate(rot_py_to(next_dir))
        } else if prev_dir != next_dir {
            // This will only work for the kind of elbows that our walk produces.
            demo_blocks[LamppostElbow]
                .clone()
                .rotate(GridRotation::from_to(Face::NX, next_dir, Face::PY).unwrap())
        } else {
            demo_blocks[LamppostSegment].clone().rotate(rot_py_to(next_dir))
        };

        m.set(this_cube, block)?;
    }

    m.set(globe_position, &demo_blocks[Lamp(true)])?;

    Ok(())
}

/// Generate a Space containing text voxels to put on the signboard for an exhibit.
///
/// The space's bounds extend upward from [0, 0, 0].
#[optimize(size)]
fn draw_exhibit_info(read_ticket: ReadTicket<'_>, exhibit: &Exhibit) -> Result<Space, InGenError> {
    let info_widgets: vui::WidgetTree = Arc::new(vui::LayoutTree::Stack {
        direction: Face::NY,
        children: vec![
            vui::leaf_widget(widgets::LargeText::new(
                read_ticket,
                block::Text::builder()
                    .string(exhibit.name.into())
                    .font(universe::Builtin::font_system16().clone())
                    .foreground(block::from_color!(palette::ALMOST_BLACK))
                    .positioning(text::Positioning {
                        x: text::PositioningX::Left,
                        line_y: text::PositioningY::BodyMiddle,
                        z: text::PositioningZ::Back,
                    })
                    .build(),
            )?),
            vui::leaf_widget(widgets::LargeText::new(
                read_ticket,
                block::Text::builder()
                    .string(
                        {
                            let t = exhibit.subtitle;
                            if t.is_empty() { "" } else { t }
                        }
                        .into(),
                    )
                    .font(universe::Builtin::font_body_text().clone())
                    .foreground(block::from_color!(palette::ALMOST_BLACK))
                    .positioning(text::Positioning {
                        x: text::PositioningX::Left,
                        line_y: text::PositioningY::BodyMiddle,
                        z: text::PositioningZ::Back,
                    })
                    .build(),
            )?),
        ],
    });

    // TODO: give it a maximum size, instead of what we currently do which is truncating later
    let space = info_widgets.to_space(
        read_ticket,
        space::Builder::default().physics(SpacePhysics::DEFAULT_FOR_BLOCK),
        vui::Gravity::new(vui::Align::Low, vui::Align::Low, vui::Align::Low),
    )?;
    Ok(space)
}

/// Tracks available land while the city is being generated.
#[derive(Clone, Debug, PartialEq)]
struct CityPlanner {
    space_bounds: GridAab,

    /// Count of blocks beyond the origin that are included in the space the planner manages.
    /// Inside of this are exhibits and outside of this is non-flat terrain.
    /// Roads stop at this distance.
    ///
    /// Kludge: This is treated as a rectangle for planning purposes even though the terrain
    /// generation treats it as a circle.
    city_radius: GridCoordinate,

    /// Each plot/exhibit that has already been placed.
    /// (This could be a spatial data structure but we're not that big yet.)
    occupied_plots: Vec<GridAab>,
}

impl CityPlanner {
    const ROAD_DIRECTIONS: [Face; 4] = [Face::PX, Face::NX, Face::PZ, Face::NZ];
    const ROAD_RADIUS: GridCoordinate = 2;
    /// Distance from the center cube to the line of cubes where lampposts are placed.
    const LAMP_POSITION_RADIUS: GridCoordinate = Self::ROAD_RADIUS + 1;
    /// Distance from the center cube to the line of the front of each placed exhibit.
    /// TODO: The units of this isn't being consistent, since it is actually + 1 from the lamps
    const PLOT_FRONT_RADIUS: GridCoordinate = Self::LAMP_POSITION_RADIUS;
    const GAP_BETWEEN_PLOTS: GridSizeCoord = 1;

    const SURFACE_Y: GridCoordinate = 1;
    const UNDERGROUND_FLOOR_Y: GridCoordinate = -10;

    #[optimize(size)]
    pub fn new(space_bounds: GridAab) -> Self {
        let city_radius = exhibits::NEEDED_RADIUS
            .min(space_bounds.upper_bounds().x - 1)
            .min(space_bounds.upper_bounds().z - 1)
            .min(-space_bounds.lower_bounds().x)
            .min(-space_bounds.lower_bounds().z);

        let mut occupied_plots = Vec::new();
        let road = GridAab::from_lower_upper(
            [
                -Self::ROAD_RADIUS,
                Self::UNDERGROUND_FLOOR_Y - 1,
                -city_radius,
            ],
            [Self::ROAD_RADIUS + 1, Self::SURFACE_Y + 2, city_radius + 1],
        );
        occupied_plots.push(road);
        occupied_plots.push(road.transform(Face::PY.clockwise().into()).unwrap());
        Self {
            space_bounds,
            city_radius,
            occupied_plots,
        }
    }

    pub fn find_plot(&mut self, plot_shape: GridAab, placement: Placement) -> Option<Gridgid> {
        // TODO: We'd like to resume the search from _when we left off_, but that's tricky since a
        // smaller plot might fit where a large one didn't. So, quadratic search it is for now.
        for d in 0..=self.city_radius {
            for street_axis in Face::PY.clockwise().iterate() {
                // TODO exercising opposite sides logic
                'search: for &left_side in &[false, true] {
                    // The translation is expressed along the +X axis street, so
                    // "left" is -Z and "right" is +Z.
                    //
                    // The rotations are about the origin cube (GridAab::ORIGIN_CUBE), so
                    // they are done with .to_positive_octant_matrix(1).

                    let mut transform = Gridgid::from_translation(GridVector::new(
                        d,
                        placement.floor(),
                        if left_side {
                            -Self::PLOT_FRONT_RADIUS - plot_shape.upper_bounds().z
                        } else {
                            Self::PLOT_FRONT_RADIUS + plot_shape.upper_bounds().z
                        },
                    )) * if left_side {
                        Gridgid::IDENTITY
                    } else {
                        (Face::PY.r180()).to_positive_octant_transform(1)
                    };
                    // Rotate to match street
                    transform = street_axis.to_positive_octant_transform(1) * transform;

                    let transformed = plot_shape
                        .transform(transform)
                        .expect("can't happen: city plot transformation failure");

                    if !self.space_bounds.contains_box(transformed) {
                        continue 'search;
                    }

                    let for_occupancy_check =
                        transformed.expand(FaceMap::splat(Self::GAP_BETWEEN_PLOTS));

                    if self.is_occupied(for_occupancy_check) {
                        continue 'search;
                    }

                    self.occupied_plots.push(transformed);
                    return Some(transform);
                }
            }
        }
        None
    }

    fn find_cube_near(&self, start_cube: Cube, directions: &[Face]) -> Option<Cube> {
        for distance in 0.. {
            let mut some_in_bounds = false;
            for &direction in directions {
                let cube = start_cube + direction.vector(distance);
                if self.space_bounds.contains_cube(cube) {
                    some_in_bounds = true;
                } else {
                    break;
                }
                if !self.is_occupied(cube.grid_aab()) {
                    return Some(cube);
                }
                if distance == 0 {
                    // no need to try multiple equivalent directions
                    break;
                }
            }
            if !some_in_bounds {
                break;
            }
        }
        None
    }

    fn is_occupied(&self, query: GridAab) -> bool {
        for occupied in self.occupied_plots.iter() {
            if occupied.intersection_cubes(query).is_some() {
                return true;
            }
        }
        false
    }

    fn y_range(&self, lower_y: GridCoordinate, upper_y: GridCoordinate) -> GridAab {
        GridAab::from_ranges([
            self.space_bounds.x_range(),
            lower_y..upper_y,
            self.space_bounds.z_range(),
        ])
    }

    /// The region that we let be non-flat ground and don't put any exhibits in despite being
    /// close to the city center.
    #[inline(never)]
    pub fn landscape_region(&self) -> GridAab {
        let bounds = self.space_bounds;
        GridAab::from_lower_upper(
            [
                bounds.lower_bounds().x,
                // This being high enough allows underground exhibits to be under this region.
                // In principle, this should be the terrain_height_function's lower bound in this
                // region, but we're not bothering to calculate that exactly.
                -1,
                bounds.lower_bounds().z,
            ],
            [
                -CityPlanner::PLOT_FRONT_RADIUS,
                bounds.upper_bounds().y,
                -CityPlanner::PLOT_FRONT_RADIUS,
            ],
        )
    }
}
