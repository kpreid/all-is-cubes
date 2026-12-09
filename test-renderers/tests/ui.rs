//! Tests of the visual appearance of [`all_is_cubes_ui`] widgets and pages,
//! as well as some of the behavior of [`Session`].

#![expect(clippy::unwrap_used, reason = "test")]

use std::sync::{Arc, Mutex};
use std::time::Instant;

use clap::Parser as _;

use all_is_cubes::arcstr::literal;
use all_is_cubes::inv;
use all_is_cubes::linking::BlockProvider;
use all_is_cubes::listen;
use all_is_cubes::math::Face;
use all_is_cubes::space;
use all_is_cubes::time;
use all_is_cubes::transaction::{self, Transaction as _};
use all_is_cubes::universe::{ReadTicket, StrongHandle, Universe, UniverseTransaction};
use all_is_cubes::util::{ConciseDebug, Refmt, YieldProgress};
use all_is_cubes_render::Rendering;
use all_is_cubes_render::camera::Viewport;
use all_is_cubes_render::raytracer::ortho::render_orthographic;

use all_is_cubes_ui::apps::{Key, Session};
use all_is_cubes_ui::notification::NotificationContent;
use all_is_cubes_ui::vui::{self, widgets};

use test_renderers_cases::u;
use test_renderers_types::RenderTestContext;

#[tokio::main]
async fn main() -> test_renderers_runner::HarnessResult {
    let args = test_renderers_runner::HarnessArgs::parse();
    test_renderers_runner::initialize_logging(&args);

    test_renderers_runner::harness_main(
        &args,
        test_renderers_types::RendererId::Raytracer,
        test_renderers_types::SuiteId::Ui,
        ui_render_tests,
        |_| std::future::ready(test_renderers_types::RtFactory),
        None,
    )
    .await
}

// Unlike the renderer tests, these tests are run just once with one renderer,
// so they are not in a library but right here.

fn ui_render_tests(c: &mut test_renderers_types::TestCaseCollector<'_>) {
    let wu = u("widget_theme_universe", create_widget_theme_universe());

    c.insert("session_initial_state", None, session_initial_state);
    c.insert("session_modal", None, session_modal);
    c.insert("session_page_pause", None, session_page_pause);
    c.insert("session_page_progress", None, session_page_progress);
    c.insert("widget_button_action", wu.clone(), widget_button_action);
    c.insert("widget_button_toggle", wu.clone(), widget_button_toggle);
    c.insert("widget_crosshair", None, widget_crosshair);
    // TODO: test for LayoutDebugFrame widget
    // TODO: test for Frame widget
    c.insert("widget_progress_bar", wu.clone(), widget_progress_bar);
    // TODO: test for Toolbar widget in isolation
    c.insert("widget_tooltip", wu, widget_tooltip);
    // TODO: test for Voxels widget
}

// --- Test cases ---------------------------------------------------------------------------------

async fn session_initial_state(mut context: RenderTestContext) {
    let session = create_session().await;
    context.compare_image(0, render_session(&session));
}

async fn session_modal(mut context: RenderTestContext) {
    let mut session = create_session().await;

    session.show_modal_message(literal!("hello"));
    advance_time(&mut session);

    context.compare_image(0, render_session(&session));
}

async fn session_page_pause(mut context: RenderTestContext) {
    let mut session = create_session().await;

    // TODO: this should not be a key-binding test
    session.input_processor.key_momentary(Key::Character('p'));
    advance_time(&mut session);

    context.compare_image(0, render_session(&session));
}

/// Exercise the full-screen progress bar page.
async fn session_page_progress(mut context: RenderTestContext) {
    let mut session = create_session().await;

    let n = NotificationContent::Progress {
        title: literal!("A Progress Notification"),
        progress: widgets::ProgressBarState::new(0.25),
        part: literal!("A Progress Part 1/2"),
    }
    .into_notification();
    session.show_notification(&n).unwrap();
    advance_time(&mut session);
    // exercise updates not just initial state
    n.set_content(NotificationContent::Progress {
        title: literal!("A Progress Notification"),
        progress: widgets::ProgressBarState::new(0.75),
        part: literal!("A Progress Part 2/2"),
    });
    advance_time(&mut session);

    context.compare_image(0, render_session(&session));
}

async fn widget_button_action(mut context: RenderTestContext) {
    let theme = widget_theme(&context);
    let widget = vui::leaf_widget(widgets::ActionButton::new(
        widgets::ButtonLabel::from(literal!("Hi")),
        &theme,
        || {},
    ));
    context.compare_image(
        0,
        render_widget(&context, &widget, vui::Gravity::splat(vui::Align::Low)),
    );
    context.compare_image(
        0,
        render_widget(&context, &widget, vui::Gravity::splat(vui::Align::Center)),
    );
    context.compare_image(
        0,
        render_widget(&context, &widget, vui::Gravity::splat(vui::Align::High)),
    );
}

async fn widget_button_toggle(mut context: RenderTestContext) {
    let theme = widget_theme(&context);
    let cell = listen::Cell::new(false);
    let widget = vui::leaf_widget(widgets::ToggleButton::new(
        cell.as_source(),
        |&v| v,
        widgets::ButtonLabel::from(literal!("Hi")),
        &theme,
        || {},
    ));
    for value in [false, true] {
        cell.set(value);
        context.compare_image(
            0,
            render_widget(&context, &widget, vui::Gravity::splat(vui::Align::Center)),
        );
    }
}

async fn widget_crosshair(mut context: RenderTestContext) {
    let theme = install_widget_theme(context.universe_mut()).await;
    let cell = listen::Cell::new(true);
    let widget = vui::leaf_widget(widgets::Crosshair::new(&theme, cell.as_source()));

    // TODO: something is going wrong with the rendering of this test: the crosshair doesn’t show
    // up sideways. Not this test’s concern, but a reason it may break in the future.

    multi_compare_widget(
        &mut context,
        &widget,
        vui::Gravity::splat(vui::Align::Center),
        |compare| {
            compare(); // check initial draw without any updates
            cell.set(false);
            compare();
            cell.set(true);
            compare();
        },
    );
}

async fn widget_progress_bar(mut context: RenderTestContext) {
    let theme = widget_theme(&context);
    let cell = listen::Cell::new(widgets::ProgressBarState::new(0.0));
    let widget = vui::leaf_widget(widgets::ProgressBar::new(
        &theme,
        Face::PX,
        cell.as_source(),
    ));
    for value in [0.0, 0.5, 1.0] {
        cell.set(widgets::ProgressBarState::new(value));
        context.compare_image(
            0,
            render_widget(&context, &widget, vui::Gravity::splat(vui::Align::Center)),
        );
    }
}

async fn widget_tooltip(mut context: RenderTestContext) {
    let icons = icons(&context);
    let state = Arc::new(Mutex::new(widgets::TooltipState::default()));
    state.lock().unwrap().set_message(literal!("Hello World"));
    let widget = vui::leaf_widget(widgets::Tooltip::new(state, icons.clone()));
    context.compare_image(
        0,
        render_widget(&context, &widget, vui::Gravity::splat(vui::Align::Center)),
    );
}

// --- Test helpers -------------------------------------------------------------------------------

async fn create_session() -> Session {
    let viewport = listen::constant(Viewport::with_scale(1.0, [256, 192]));
    let start_time = Instant::now();
    let session: Session = Session::builder().ui(viewport).build().await;
    log::trace!(
        "created session in {}",
        start_time.elapsed().refmt(&ConciseDebug)
    );
    session
}

async fn create_widget_theme_universe() -> Arc<Universe> {
    let mut u = Universe::new();
    install_widget_theme(&mut u).await;
    Arc::from(u)
}

async fn install_widget_theme(u: &mut Universe) -> widgets::WidgetTheme {
    let mut txn = UniverseTransaction::default();
    let theme = widgets::WidgetTheme::new(u.read_ticket(), &mut txn, YieldProgress::noop())
        .await
        .unwrap();
    inv::Icons::new(&mut txn, YieldProgress::noop())
        .await
        .install(u.read_ticket(), &mut txn)
        .unwrap();
    txn.execute(u, (), &mut transaction::no_outputs).unwrap();
    theme
}

fn widget_theme(context: &RenderTestContext) -> widgets::WidgetTheme {
    widgets::WidgetTheme::from_provider(BlockProvider::using(context.universe()).unwrap())
}
fn icons(context: &RenderTestContext) -> BlockProvider<inv::Icons> {
    BlockProvider::using(context.universe()).unwrap()
}

fn advance_time(session: &mut Session) {
    session.frame_clock.advance_by(session.universe().clock().schedule().delta_t());
    let step = session.maybe_step_universe();
    assert_ne!(step, None);
}

fn render_session(session: &Session) -> Rendering {
    let start_time = Instant::now();
    let rendering = render_orthographic(
        session.read_tickets().ui,
        session.ui_view().get().space.as_ref().unwrap(),
    );
    log::trace!(
        "rendered session ui in {}",
        start_time.elapsed().refmt(&ConciseDebug)
    );
    rendering
}

/// Instantiate a widget and render it once.
///
/// Note that this cannot test that widgets correctly redraw when their inputs change.
fn render_widget(
    context: &RenderTestContext,
    widget: &vui::WidgetTree,
    gravity: vui::Gravity,
) -> Rendering {
    let start_time = Instant::now();
    let mut txn = UniverseTransaction::default();
    let space_handle = txn.insert_anonymous(
        widget
            .to_space(
                context.universe().read_ticket(),
                space::Builder::default(),
                gravity,
            )
            .unwrap(),
    );
    let space_to_render_time = Instant::now();
    let rendering = render_orthographic(txn.read_ticket(), &space_handle);
    let end_time = Instant::now();
    log::trace!(
        "render_widget: {} to_space, {} render",
        space_to_render_time.saturating_duration_since(start_time).refmt(&ConciseDebug),
        end_time.saturating_duration_since(space_to_render_time).refmt(&ConciseDebug),
    );

    rendering
}

/// Instantiate a widget and prepare to render it several times.
fn multi_compare_widget(
    context: &mut RenderTestContext,
    widget: &vui::WidgetTree,
    gravity: vui::Gravity,
    test_procedure: impl FnOnce(&mut dyn FnMut()),
) {
    let space = widget
        .to_space(
            context.universe().read_ticket(),
            space::Builder::default(),
            gravity,
        )
        .unwrap();
    let space_handle = StrongHandle::from(context.universe_mut().insert_anonymous(space));

    test_procedure(&mut || {
        let read_ticket = context.universe().read_ticket();
        vui::synchronize_widgets(
            ReadTicket::stub(),
            read_ticket,
            &space_handle.read(read_ticket).unwrap(),
        );
        context.universe_mut().step(false);
        context.universe_mut().compute_outside_step(time::Deadline::Whenever);
        context.compare_image(
            0,
            render_orthographic(context.universe().read_ticket(), &space_handle),
        )
    });
}
