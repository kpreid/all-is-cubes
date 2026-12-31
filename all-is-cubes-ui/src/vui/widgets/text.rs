use alloc::borrow::Cow;
use alloc::boxed::Box;
use alloc::sync::Arc;

use descriptive_unwrap::ResultExt as _;

use all_is_cubes::arcstr::ArcStr;
use all_is_cubes::block::{self, Resolution::*, Text};
use all_is_cubes::listen;
use all_is_cubes::math::{Cube, GridAab, GridSize, Gridgid};
use all_is_cubes::space::{CubeTransaction, SpaceTransaction};
use all_is_cubes::text;
use all_is_cubes::universe::{self, ReadTicket};

use crate::vui::{self, widgets};

// -------------------------------------------------------------------------------------------------

/// Widget which draws text using a block per font pixel.
///
/// It is “large” in that it is not building blocks that fit entire characters.
#[derive(Clone, Debug)]
pub struct LargeText {
    /// Text to be displayed, and its style.
    ///
    /// The `resolution` field is ignored.
    /// The `positioning` field does not override UI layout gravity but does affect the
    /// relationships among the text’s lines.
    text: Text,

    bounding_voxels: GridAab,
}

impl LargeText {
    /// Constructs a [`LargeText`].
    ///
    /// `read_ticket` will be used to access the font of the text to determine its size for layout.
    /// If the font changes size later, that will be ignored.
    #[expect(clippy::missing_errors_doc)]
    pub fn new(read_ticket: ReadTicket<'_>, text: Text) -> Result<Self, universe::HandleError> {
        Ok(Self {
            // TODO: offer rendering_bounding_voxels as an option?
            bounding_voxels: text.measure(read_ticket)?.logical_bounding_voxels(),
            text,
        })
    }

    fn bounds(&self) -> GridAab {
        self.bounding_voxels
    }
}

impl vui::Layoutable for LargeText {
    fn requirements(&self) -> vui::LayoutRequest {
        vui::LayoutRequest {
            minimum: self.bounds().size(),
        }
    }
}

impl vui::Widget for LargeText {
    fn controller(
        self: Arc<Self>,
        context: &vui::WidgetContext<'_, '_>,
    ) -> Result<Box<dyn vui::WidgetController>, vui::InWidgetError> {
        let mut txn = SpaceTransaction::default();
        let draw_bounds = self.bounds();
        let text_bounds = context.grant().shrink_to(draw_bounds.size(), false).bounds;
        self.text.draw_voxels_to_transaction(
            context.ui_read_ticket(),
            &mut txn,
            Gridgid::from_translation(text_bounds.lower_bounds() - draw_bounds.lower_bounds()),
        )?;

        Ok(widgets::OneshotController::new(txn))
    }
}

// -------------------------------------------------------------------------------------------------

/// Widget which draws a static [`Text`] for use as a text label in UI.
///
/// It is also used as part of [`ButtonLabel`](crate::vui::widgets::ButtonLabel)s.
///
/// For changing text, use [`TextBox`] instead.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct Label {
    text: ArcStr,
    font: text::Font,
    positioning: Option<text::Positioning>,
    layout_request: vui::LayoutRequest,
}

impl Label {
    /// Constructs a [`Label`] that draws the given text, with the standard UI label font.
    pub fn new(string: ArcStr) -> Self {
        Self::with_style(
            ReadTicket::stub(),
            string,
            universe::Builtin::font_system16().clone(),
            None,
        )
        .err_is_unreachable() // system font is always available
    }

    /// Constructs a [`Label`] that draws the given text, with a specified font
    /// and optional positioning override.
    ///
    /// If `positioning` is not specified, then the text positioning is determined by the
    /// [`vui::Gravity`] of the widget layout this label is part of.
    ///
    /// # Errors
    ///
    /// Returns an error if `read_ticket` is not sufficient to read `font`.
    pub fn with_style(
        read_ticket: ReadTicket<'_>,
        string: ArcStr,
        font: text::Font,
        positioning: Option<text::Positioning>,
    ) -> Result<Self, universe::HandleError> {
        let mut new_self = Self {
            text: string,
            font,
            positioning,
            layout_request: vui::LayoutRequest::EMPTY,
        };

        new_self.layout_request = vui::LayoutRequest {
            // Note that we use `Align::Low` (or we could equivalently use `Align::High`).
            // If we were to use `Center`, then we might create bounds 1 block wider than is
            // actually needed because the underlying text rendering would be centering within
            // a cube, so for example a 1.5-cube-long text would occupy 3 cubes by sticking
            // out 0.25 on each end, even though it would actually fit in 2.
            //
            // When we actually go to render text, we'll use the actual gravity and bounds,
            // so this alignment choice won't matter.
            minimum: new_self
                .text(vui::Gravity::splat(vui::Align::Low))
                .measure(read_ticket)?
                .logical_bounding_blocks()
                .size(),
        };

        Ok(new_self)
    }

    /// Creates and returns the [`Text`] object this widget displays.
    pub(crate) fn text(&self, gravity: vui::Gravity) -> Text {
        text_for_widget(
            self.text.clone(),
            self.font.clone(),
            self.positioning.unwrap_or_else(|| gravity_to_positioning(gravity, true)),
        )
    }
}

impl vui::Layoutable for Label {
    fn requirements(&self) -> vui::LayoutRequest {
        self.layout_request.clone()
    }
}

impl vui::Widget for Label {
    fn controller(
        self: Arc<Self>,
        context: &vui::WidgetContext<'_, '_>,
    ) -> Result<Box<dyn vui::WidgetController>, vui::InWidgetError> {
        // TODO: memoize `Text` construction for slightly more efficient reuse of widget

        Ok(widgets::OneshotController::new(draw_text_txn(
            context.ui_read_ticket(),
            &self.text(context.grant().gravity),
            context.grant(),
            true,
        )?))
    }
}

impl From<ArcStr> for Label {
    /// Constructs a [`Label`] that draws the given text, with the standard UI label font.
    fn from(value: ArcStr) -> Self {
        Self::new(value)
    }
}

impl universe::VisitHandles for Label {
    fn visit_handles(&self, visitor: &mut dyn universe::HandleVisitor) {
        let Self {
            text,
            font,
            positioning: _,
            layout_request: _,
        } = self;
        text.visit_handles(visitor);
        font.visit_handles(visitor);
    }
}

// -------------------------------------------------------------------------------------------------

/// Widget which draws [`Text`] that can change, to be used for textual content,
/// or labels which change.
///
// TODO: And editable text, eventually.
///
/// For text which does not change, use [`Label`] instead.
//---
// TODO: better name
// TODO: have some common styling/layout structure we can share with Label
#[derive(Clone, Debug)]
pub struct TextBox {
    text_source: listen::DynSource<ArcStr>,
    font: text::Font,
    positioning: Option<text::Positioning>,
    // TODO: offer minimum size in terms of a sample string?
    minimum_size: GridSize,
    // TODO: framed: bool,
}

impl TextBox {
    /// Constructs a [`TextBox`] that draws the given text, with the standard UI label font
    /// and no border.
    pub fn dynamic_label(text_source: listen::DynSource<ArcStr>, minimum_size: GridSize) -> Self {
        Self {
            text_source,
            font: universe::Builtin::font_system16().clone(),
            positioning: None,
            minimum_size,
        }
    }
}

impl vui::Layoutable for TextBox {
    fn requirements(&self) -> vui::LayoutRequest {
        vui::LayoutRequest {
            minimum: self.minimum_size,
        }
    }
}

impl vui::Widget for TextBox {
    fn controller(
        self: Arc<Self>,
        context: &vui::WidgetContext<'_, '_>,
    ) -> Result<Box<dyn vui::WidgetController>, vui::InWidgetError> {
        Ok(Box::new(TextBoxController {
            todo: listen::Flag::listening(false, &self.text_source),
            grant: *context.grant(),
            definition: self,
        }))
    }
}

impl universe::VisitHandles for TextBox {
    fn visit_handles(&self, visitor: &mut dyn universe::HandleVisitor) {
        let Self {
            text_source: _,
            font,
            positioning: _,
            minimum_size: _,
        } = self;
        font.visit_handles(visitor);
    }
}

/// [`WidgetController`] for [`TextBox`].
#[derive(Debug)]
struct TextBoxController {
    definition: Arc<TextBox>,
    todo: listen::Flag,
    grant: vui::LayoutGrant,
}

impl vui::WidgetController for TextBoxController {
    fn step(
        &mut self,
        context: &vui::WidgetContext<'_, '_>,
    ) -> Result<vui::StepSuccess, vui::StepError> {
        if self.todo.get_and_clear() {
            context.request_draw();
        }

        // TODO: use waking
        Ok((vui::WidgetTransaction::default(), vui::Then::Step))
    }

    fn draw(
        &mut self,
        context: &vui::WidgetContext<'_, '_>,
        _from_scratch: bool,
    ) -> Result<vui::WidgetTransaction, vui::InWidgetError> {
        draw_text_txn(
            context.ui_read_ticket(),
            &text_for_widget(
                self.definition.text_source.get(),
                self.definition.font.clone(),
                self.definition
                    .positioning
                    .unwrap_or_else(|| gravity_to_positioning(self.grant.gravity, true)),
            ),
            &self.grant,
            false, // overwrite any previous text
        )
    }
}

impl universe::VisitHandles for TextBoxController {
    fn visit_handles(&self, visitor: &mut dyn universe::HandleVisitor) {
        let Self {
            definition,
            todo: _,
            grant: _,
        } = self;
        definition.visit_handles(visitor);
    }
}

// -------------------------------------------------------------------------------------------------

fn text_for_widget(text: ArcStr, font: text::Font, positioning: text::Positioning) -> Text {
    Text::builder()
        .resolution(R32)
        .string(text)
        .font(font)
        .positioning(positioning)
        .build()
}

fn gravity_to_positioning(gravity: vui::Gravity, ignore_y: bool) -> text::Positioning {
    text::Positioning {
        x: match gravity.x {
            vui::Align::Low => text::PositioningX::Left,
            vui::Align::Center => text::PositioningX::Center,
            vui::Align::High => text::PositioningX::Right,
        },
        line_y: if ignore_y {
            text::PositioningY::BodyMiddle
        } else {
            match gravity.y {
                vui::Align::Low => text::PositioningY::BodyBottom,
                vui::Align::Center => text::PositioningY::BodyMiddle,
                vui::Align::High => text::PositioningY::BodyTop,
            }
        },
        z: match gravity.z {
            vui::Align::Low | vui::Align::Center => text::PositioningZ::Back,
            vui::Align::High => text::PositioningZ::Front,
        },
    }
}

/// Computes the positioning with which to draw text given a grant, and returns
/// a function which can generate the blocks making up the text.
///
/// If `shrink` is true, does not affect cubes outside the bounds of the text.
/// If `shrink` is false, draws to the entire grant.
pub(crate) fn draw_text_blocks<'i>(
    read_ticket: ReadTicket<'_>,
    text: Cow<'i, Text>,
    full_grant: &vui::LayoutGrant,
    shrink: bool,
) -> Result<(GridAab, impl Fn(Cube) -> block::Block + use<'i>), universe::HandleError> {
    let text_aabb = text.measure(read_ticket)?.logical_bounding_blocks();
    let shrunk_grant = full_grant.shrink_to(text_aabb.size(), true);
    let translation = shrunk_grant.bounds.lower_bounds() - text_aabb.lower_bounds();

    // This is like `Text::installation()` but if the text ends up too big it is truncated.
    // TODO: But it shouldn't necessarily be truncated to the lower-left corner which is what
    // our choice of translation calculation is doing
    let output_bounds = if shrink {
        shrunk_grant.bounds
    } else {
        full_grant.bounds
    };
    Ok((output_bounds, move |cube| {
        if !shrink && !shrunk_grant.bounds.contains_cube(cube) {
            // The text doesn't touch this cube, so don't use the text primitive.
            block::AIR
        } else {
            block::Block::from_primitive(block::Primitive::Text {
                text: (*text).clone(),
                offset: cube.lower_bounds().to_vector() - translation,
            })
        }
    }))
}

/// Produce a transaction for a widget to draw text in its grant.
///
/// If `shrink` is true, does not affect cubes outside the bounds of the text.
/// If `shrink` is false, draws to the entire grant.
pub(crate) fn draw_text_txn(
    read_ticket: ReadTicket<'_>,
    text: &Text,
    full_grant: &vui::LayoutGrant,
    shrink: bool,
) -> Result<SpaceTransaction, vui::InWidgetError> {
    let (bounds, block_fn) =
        draw_text_blocks(read_ticket, Cow::Borrowed(text), full_grant, shrink)?;
    Ok(SpaceTransaction::filling(bounds, |cube| {
        CubeTransaction::replacing(None, Some(block_fn(cube)))
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vui::Layoutable as _;
    use all_is_cubes::arcstr::literal;
    use all_is_cubes::euclid::size3;
    use all_is_cubes::math::{GridSizeCoord, Rgba};
    use all_is_cubes::space::{self, SpacePhysics};
    use all_is_cubes::universe::ReadTicket;

    #[test]
    fn large_text_size() {
        let text = "abc";
        let widget = LargeText::new(
            ReadTicket::stub(),
            Text::builder()
                .string(text.into())
                .font(universe::Builtin::font_system16().clone())
                .foreground(block::from_color!(Rgba::WHITE))
                .positioning(text::Positioning {
                    x: text::PositioningX::Left,
                    line_y: text::PositioningY::BodyTop,
                    z: text::PositioningZ::Back,
                })
                .build(),
        )
        .unwrap();
        assert_eq!(
            widget.requirements(),
            vui::LayoutRequest {
                minimum: size3(7 * GridSizeCoord::try_from(text.len()).unwrap(), 16, 1)
            }
        );
    }

    #[test]
    fn label_layout() {
        let tree: vui::WidgetTree = vui::leaf_widget(Label::new(literal!("hi")));

        // to_space() serves as a widget building sanity check. TODO: make a proper widget tester
        tree.to_space(
            ReadTicket::stub(),
            space::Builder::default().physics(SpacePhysics::DEFAULT_FOR_BLOCK),
            vui::Gravity::new(vui::Align::Center, vui::Align::Center, vui::Align::Low),
        )
        .unwrap();
    }

    #[macro_rules_attribute::apply(all_is_cubes::util::cartesian_product_test)]
    fn label_requirements(
        #[case(empty = literal!(""))]
        #[case(a = literal!("a"))]
        #[case(ab = literal!("ab"))]
        #[case(abc = literal!("abc"))]
        #[case(abcd = literal!("abcd"))]
        #[case(abcde = literal!("abcde"))]
        #[case(abcdef = literal!("abcdef"))]
        string: ArcStr,
    ) {
        let expected_text_width = 7 * string.len() as u32;
        let label = Label::new(string.clone());

        let tree = vui::leaf_widget(label);

        assert_eq!(
            Text::builder()
                .string(string)
                .font(universe::Builtin::font_system16().clone())
                .build()
                .measure(ReadTicket::stub())
                .unwrap()
                .logical_bounding_voxels()
                .size()
                .width,
            expected_text_width
        );
        let z = u32::from(expected_text_width != 0);
        assert_eq!(
            tree.requirements(),
            vui::LayoutRequest {
                minimum: size3(expected_text_width.div_ceil(32), z, z)
            }
        );
    }
}
