use core::assert_matches;

use descriptive_unwrap::{OptionExt as _, ResultExt as _};

use crate::block::{
    self, AIR, Block, BlockAttributes, Evoxel, Evoxels, MinEval, Modifier, Resolution, TickAction,
    VoxelIndex,
};
use crate::math::{Face, GridAab, GridCoordinate, GridRotation, GridVector, Vol};
use crate::op::Operation;
use crate::time;
use crate::universe;

/// Data for [`Modifier::Move`]; displaces the block out of the grid, cropping it.
/// A pair of `Move`s can depict a block moving between two cubes.
///
/// # Animation
///
/// * If the `distance` is zero then the modifier will remove itself, if possible,
///   on the next tick.
/// * If the `distance` and `velocity` are such that the block is out of view and will
///   never start being in view, the block will be replaced with [`AIR`].
///
/// (TODO: Define the conditions for “if possible”.)
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
#[cfg_attr(feature = "arbitrary", derive(arbitrary::Arbitrary))]
#[non_exhaustive]
pub struct Move {
    /// The direction in which the block is displaced.
    pub direction: Face,

    /// The granularity in which the displacement is expressed.
    pub resolution: Resolution,

    /// The distance, in units of `self.resolution`, by which it is displaced.
    pub distance: u8,

    /// The amount by which `self.distance` is changing every time
    /// `self.schedule` fires.
    pub velocity: i8,

    /// When to apply the velocity.
    ///
    /// If `self.velocity` is zero, this is ignored.
    pub schedule: time::Recurrence,
}

impl Move {
    /// TODO: make a cleaner, less internals-ish constructor
    pub fn new(direction: Face, resolution: Resolution, distance: u8, velocity: i8) -> Self {
        Self {
            direction,
            resolution,
            distance,
            velocity,
            schedule: time::Recurrence::EVERY_TICK,
        }
    }

    /// Create a pair of [`Move`]s to displace a block.
    /// The first goes on the block being moved, and the second on the air
    /// it's moving into.
    //---
    // TODO: This is going to need to change again in order to support
    // moving one block in and another out at the same time.
    //
    // TODO: This would be a good candidate for an example
    #[must_use]
    pub fn into_paired(self) -> [Self; 2] {
        let complement = self.complement();
        [self, complement]
    }

    /// Calculate the modifier which should be paired with this one, and located at the adjacent
    /// cube pointed to by [`Self::direction`], to produce a complete moving block across two
    /// cubes.
    #[must_use]
    pub fn complement(&self) -> Self {
        Move {
            direction: self.direction.opposite(),
            resolution: self.resolution,
            distance: u8::from(self.resolution) - self.distance,
            velocity: -self.velocity,
            schedule: self.schedule,
        }
    }

    /// Rotate the movement direction as specified.
    #[must_use]
    pub fn rotate(mut self, rotation: GridRotation) -> Self {
        self.direction = rotation.transform(self.direction);
        self
    }

    /// Note that `Modifier::Move` does some preprocessing to keep this simpler.
    pub(super) fn evaluate(
        &self,
        block: &Block,
        this_modifier_index: usize,
        mut input: MinEval,
        filter: &block::EvalFilter<'_>,
    ) -> Result<MinEval, block::InEvalError> {
        let Move {
            direction,
            resolution: movement_resolution,
            distance,
            velocity,
            schedule,
        } = *self;

        // Apply Quote to ensure that the block's own `tick_action` and other effects
        // don't interfere with movement or cause duplication.
        // (In the future we may want a more nuanced policy that allows internal changes,
        // but that will involve some sort of predicate and transformation on tick actions.)
        input = block::Quote::default().evaluate(input, filter)?;

        // TODO: short-circuit case when distance is 0 (but don't break animation)

        let (input_attributes, input_voxels) = input.into_parts();

        // The resolution of the output evaluation must be at least the resolution of the voxels
        // being moved, and also at least the resolution of the movement.
        let (output_resolution, resolution_increase, _) =
            input_voxels.resolution().least_common_multiple_and_scales(movement_resolution);

        // Bounds of the input, expressed in the resolution of the output.
        let original_bounds_in_res =
            input_voxels.bounds().multiply(GridCoordinate::from(resolution_increase));

        let distance_in_res = GridCoordinate::from(distance)
            * GridCoordinate::from(output_resolution)
            / GridCoordinate::from(movement_resolution);
        let translation_in_res = direction.vector(distance_in_res);

        // This will be None if the displacement puts the block entirely out of view.
        let displaced_bounds: Option<GridAab> = original_bounds_in_res
            .translate(translation_in_res)
            .intersection_cubes(GridAab::for_block(output_resolution));

        let animation_op: Option<Operation> = if displaced_bounds.is_none() && velocity >= 0 {
            // Displaced to invisibility; turn into just plain air.
            Some(Operation::Become(AIR))
        } else if translation_in_res == GridVector::zero() && velocity == 0
            || distance == 0 && velocity < 0
        {
            // Either a stationary displacement which is invisible, or an animated one which has finished its work.
            assert_matches!(&block.modifiers()[this_modifier_index], Modifier::Move(m) if m == self);
            let mut new_block = block.clone();
            new_block.modifiers_mut().remove(this_modifier_index); // TODO: What if other modifiers want to do things?
            Some(Operation::Become(new_block))
        } else if velocity != 0 {
            // Movement in progress.
            assert_matches!(&block.modifiers()[this_modifier_index], Modifier::Move(m) if m == self);
            let mut new_block = block.clone();
            {
                let modifiers = new_block.modifiers_mut();

                // Update the distance for the next step.
                #[expect(clippy::shadow_unrelated)]
                if let Modifier::Move(Move {
                    distance, velocity, ..
                }) = &mut modifiers[this_modifier_index]
                {
                    *distance = i32::from(*distance)
                            .saturating_add(i32::from(*velocity))
                            .clamp(0, i32::from(VoxelIndex::MAX))
                            .try_into()
                            .err_is_unreachable(/* clamped to range */);
                }

                // Do not include any other modifiers.
                // The modifiers themselves are responsible for doing so.
                modifiers.truncate(this_modifier_index + 1);
            }
            Some(Operation::Become(new_block))
        } else {
            // Stationary displacement; take no action
            None
        };

        let animation_hint = if animation_op.is_some() {
            input_attributes.animation_hint
                | block::AnimationHint::replacement(block::AnimationChange::Shape)
        } else {
            input_attributes.animation_hint
        };

        let attributes = BlockAttributes {
            animation_hint,
            tick_action: animation_op.map(|operation| TickAction {
                operation,
                schedule,
            }),
            ..input_attributes
        };

        Ok(match displaced_bounds {
            Some(displaced_bounds) => {
                block::Budget::decrement_voxels(
                    &filter.budget,
                    displaced_bounds.volume().none_is_unreachable(),
                )?;

                let displaced_voxels = match input_voxels.single_voxel() {
                    None => {
                        let indices = input_voxels.indices();
                        Evoxels::from_paletted(
                            output_resolution,
                            input_voxels.palette_arc(),
                            Vol::from_fn(displaced_bounds, |cube| {
                                indices[(cube - translation_in_res) / resolution_increase]
                            }),
                        )
                    }
                    Some(voxel) => Evoxels::repeat(output_resolution, displaced_bounds, voxel),
                };
                MinEval::new(attributes, displaced_voxels)
            }
            None => MinEval::new(attributes, Evoxels::from_one(Evoxel::AIR)),
        })
    }
}

const impl From<Move> for Modifier {
    fn from(value: Move) -> Self {
        Modifier::Move(value)
    }
}

impl universe::VisitHandles for Move {
    fn visit_handles(&self, _visitor: &mut dyn universe::HandleVisitor) {
        let Move {
            direction: _,
            resolution: _,
            distance: _,
            velocity: _,
            schedule: _,
        } = self;
    }
}

#[cfg(test)]
#[cfg(not(miri))] // all these tests involve many bulk voxels, and no unsafe
mod tests {
    use super::*;
    use crate::block::{Composite, EvaluatedBlockEq, Resolution::*, VoxelOpacityMask};
    use crate::content::make_some_blocks;
    use crate::math::{FaceMap, GridPoint, OpacityCategory, Rgb, Rgba, Vol, rgba_const, zo32};
    use crate::space::{self, Space};
    use crate::universe::{ReadTicket, Universe};
    use pretty_assertions::assert_eq;

    #[test]
    fn move_atom_block_evaluation() {
        let resolution = R2;
        let color = rgba_const!(1.0, 0.0, 0.0, 1.0);
        let original = Block::from(color);
        let moved = original.clone().with_modifier(Move {
            direction: Face::PY,
            resolution,
            distance: 1,
            velocity: 0,
            schedule: time::Recurrence::EVERY_TICK,
        });

        let expected_bounds = GridAab::from_lower_size([0, 1, 0], [2, 1, 2]);

        let ev_original = original.evaluate(ReadTicket::stub()).unwrap();
        let ev_moved = moved.evaluate(ReadTicket::stub()).unwrap();
        assert_eq!(
            ev_moved,
            EvaluatedBlockEq {
                block: moved,
                attributes: ev_original.attributes().clone(),
                voxels: Evoxels::repeat(
                    resolution,
                    expected_bounds,
                    Evoxel::from_block(&ev_original)
                )
                .into(),
                cost: block::Cost {
                    components: ev_original.cost.components + 1,
                    voxels: expected_bounds.volume_f64() as u32,
                    recursion: 0
                },
                derived: Some(block::Derived {
                    color: color.to_rgb().with_alpha(zo32(2. / 3.)),
                    face_colors: FaceMap {
                        nx: color.to_rgb().with_alpha(zo32(0.5)),
                        ny: color.to_rgb().with_alpha(zo32(1.0)),
                        nz: color.to_rgb().with_alpha(zo32(0.5)),
                        px: color.to_rgb().with_alpha(zo32(0.5)),
                        py: color.to_rgb().with_alpha(zo32(1.0)),
                        pz: color.to_rgb().with_alpha(zo32(0.5)),
                    },
                    light_emission: Rgb::ZERO,
                    opaque: FaceMap::splat(false).with(Face::PY, true),
                    visible: true,
                    uniform_collision: None,
                    voxel_opacity_mask: VoxelOpacityMask::new_raw(
                        resolution,
                        Vol::repeat(expected_bounds, OpacityCategory::Opaque)
                    ),
                })
            }
        );
    }

    #[test]
    fn move_voxel_block_evaluation_same_resolution() {
        let mut universe = Universe::new();
        let resolution = R2;
        let color = rgba_const!(1.0, 0.0, 0.0, 1.0);
        let original = Block::builder()
            .voxels_fn(resolution, |_| Block::from(color))
            .unwrap()
            .build_into(&mut universe);

        let moved = original.clone().with_modifier(Move {
            direction: Face::PY,
            resolution,
            distance: 1,
            velocity: 0,
            schedule: time::Recurrence::EVERY_TICK,
        });

        let expected_bounds = GridAab::from_lower_size([0, 1, 0], [2, 1, 2]);

        let ev_original = original.evaluate(universe.read_ticket()).unwrap();
        let ev_moved = moved.evaluate(universe.read_ticket()).unwrap();
        assert_eq!(
            ev_moved,
            EvaluatedBlockEq {
                block: moved,
                attributes: ev_original.attributes().clone(),
                voxels: Evoxels::repeat(
                    resolution,
                    expected_bounds,
                    Evoxel::from_block(&ev_original)
                )
                .into(),
                cost: block::Cost {
                    components: ev_original.cost.components + 1,
                    voxels: 2u32.pow(3) * 3 / 2, // original recur + 1/2 block of Move
                    recursion: 0
                },
                derived: Some(block::Derived {
                    color: color.to_rgb().with_alpha(zo32(2. / 3.)),
                    face_colors: FaceMap {
                        nx: color.to_rgb().with_alpha(zo32(0.5)),
                        ny: color.to_rgb().with_alpha(zo32(1.0)),
                        nz: color.to_rgb().with_alpha(zo32(0.5)),
                        px: color.to_rgb().with_alpha(zo32(0.5)),
                        py: color.to_rgb().with_alpha(zo32(1.0)),
                        pz: color.to_rgb().with_alpha(zo32(0.5)),
                    },
                    light_emission: Rgb::ZERO,
                    opaque: FaceMap::splat(false).with(Face::PY, true),
                    visible: true,
                    uniform_collision: None,
                    voxel_opacity_mask: VoxelOpacityMask::new_raw(
                        resolution,
                        Vol::repeat(expected_bounds, OpacityCategory::Opaque)
                    ),
                })
            }
        );
    }

    #[test]
    fn move_voxel_block_evaluation_different_resolution() {
        let mut universe = Universe::new();
        let block_resolution = R2;
        let move_resolution = R4;
        let color = rgba_const!(1.0, 0.0, 0.0, 1.0);
        let original = Block::builder()
            .voxels_fn(block_resolution, |_| Block::from(color))
            .unwrap()
            .build_into(&mut universe);

        let moved = original.clone().with_modifier(Move {
            direction: Face::PY,
            resolution: move_resolution,
            distance: 1,
            velocity: 0,
            schedule: time::Recurrence::EVERY_TICK,
        });

        let expected_bounds = GridAab::from_lower_size([0, 1, 0], [4, 3, 4]);

        let ev_original = original.evaluate(universe.read_ticket()).unwrap();
        let ev_moved = moved.evaluate(universe.read_ticket()).unwrap();
        assert_eq!(
            ev_moved,
            EvaluatedBlockEq {
                block: moved,
                attributes: ev_original.attributes().clone(),
                voxels: Evoxels::repeat(
                    move_resolution,
                    expected_bounds,
                    Evoxel::from_block(&ev_original)
                )
                .into(),
                cost: block::Cost {
                    components: ev_original.cost.components + 1,
                    voxels: 2 * 2 * 2 + 4 * 4 * 3, // original recur + 3/4 block of Move
                    recursion: 0
                },
                derived: Some(block::Derived {
                    color: color.to_rgb().with_alpha(zo32(20. / (6. * 4.))),
                    face_colors: FaceMap {
                        nx: color.to_rgb().with_alpha(zo32(0.75)),
                        ny: color.to_rgb().with_alpha(zo32(1.0)),
                        nz: color.to_rgb().with_alpha(zo32(0.75)),
                        px: color.to_rgb().with_alpha(zo32(0.75)),
                        py: color.to_rgb().with_alpha(zo32(1.0)),
                        pz: color.to_rgb().with_alpha(zo32(0.75)),
                    },
                    light_emission: Rgb::ZERO,
                    opaque: FaceMap::splat(false).with(Face::PY, true),
                    visible: true,
                    uniform_collision: None,
                    voxel_opacity_mask: VoxelOpacityMask::new_raw(
                        move_resolution,
                        Vol::repeat(expected_bounds, OpacityCategory::Opaque)
                    ),
                })
            }
        );
    }

    /// [`Modifier::Move`] incorporates [`Modifier::Quote`] to ensure that no conflicting
    /// effects happen.
    #[test]
    fn move_also_quotes() {
        let universe = Universe::new();
        let original = Block::builder()
            .color(Rgba::WHITE)
            .tick_action(Some(TickAction::from(Operation::Become(AIR))))
            .build();
        let moved = original.with_modifier(Move {
            direction: Face::PY,
            resolution: R2,
            distance: 1,
            velocity: 0,
            schedule: time::Recurrence::EVERY_TICK,
        });

        assert_eq!(
            moved.evaluate(universe.read_ticket()).unwrap().attributes().tick_action,
            None
        );
    }

    /// Set up a `Modifier::Move`, let it run, and then allow assertions to be made about the result.
    fn move_block_test(
        direction: Face,
        velocity: i8,
        checker: impl FnOnce(space::Read<'_>, &Block),
    ) {
        let [block] = make_some_blocks();
        let [move_out, move_in] = Move::new(direction, R16, 0, velocity).into_paired();
        let space = Space::builder(GridAab::from_lower_upper([-1, -1, -1], [2, 2, 2]))
            .build_and_mutate(|m| {
                m.set([0, 0, 0], block.clone().with_modifier(move_out))?;
                m.set(
                    GridPoint::origin() + direction.normal_vector(),
                    block.clone().with_modifier(move_in),
                )?;
                Ok(())
            })
            .unwrap();
        let mut universe = Universe::new();
        let space = universe.insert("space".into(), space).unwrap();
        // TODO: We need a "step until idle" function, or for the UniverseStepInfo to convey how many blocks were updated / are waiting
        // TODO: Some tests will want to look at the partial results
        for _ in 0..257 {
            universe.step(false, time::Deadline::Whenever);
        }
        checker(space.read(universe.read_ticket()).unwrap(), &block);
    }

    #[test]
    fn velocity_zero() {
        move_block_test(Face::PX, 0, |space, block| {
            assert_eq!(&space[[0, 0, 0]], block);
            assert_eq!(&space[[1, 0, 0]], &AIR);
        });
    }

    #[test]
    fn velocity_slow() {
        move_block_test(Face::PX, 1, |space, block| {
            assert_eq!(&space[[0, 0, 0]], &AIR);
            assert_eq!(&space[[1, 0, 0]], block);
        });
    }

    #[test]
    fn velocity_whole_cube_in_one_tick() {
        move_block_test(Face::PX, 16, |space, block| {
            assert_eq!(&space[[0, 0, 0]], &AIR);
            assert_eq!(&space[[1, 0, 0]], block);
        });
    }

    /// Check the behavior of a `Move` modifier under a `Rotate` modifier.
    /// In particular, we want to make sure the outcome doesn’t end up doubly-rotated.
    #[test]
    fn move_inside_rotation() {
        let universe = Universe::new();
        let [base] = make_some_blocks();
        const R: Modifier = Modifier::Rotate(Face::PY.clockwise());

        let block = base
            .clone()
            .with_modifier(Move {
                direction: Face::PX,
                resolution: R32,
                distance: 10,
                velocity: 10,
                schedule: time::Recurrence::EVERY_TICK,
            })
            .with_modifier(R);

        let expected_after_tick = base
            .with_modifier(Move {
                direction: Face::PX,
                resolution: R32,
                distance: 20,
                velocity: 10,
                schedule: time::Recurrence::EVERY_TICK,
            })
            .with_modifier(R);

        assert_eq!(
            block.evaluate(universe.read_ticket()).unwrap().attributes().tick_action,
            Some(TickAction::from(Operation::Become(expected_after_tick)))
        );
    }

    /// Test [`Move`] acting within another modifier ([`Composite`]).
    #[test]
    fn move_inside_composite_destination() {
        let universe = Universe::new();
        let [base, extra] = make_some_blocks();
        let composite = Composite::new(extra, block::CompositeOperator::Over);

        let block = base
            .clone()
            .with_modifier(Move {
                direction: Face::PX,
                resolution: R32,
                distance: 10,
                velocity: 10,
                schedule: time::Recurrence::EVERY_TICK,
            })
            .with_modifier(composite.clone());

        let expected_after_tick = base
            .with_modifier(Move {
                direction: Face::PX,
                resolution: R32,
                distance: 20,
                velocity: 10,
                schedule: time::Recurrence::EVERY_TICK,
            })
            .with_modifier(composite);

        assert_eq!(
            block.evaluate(universe.read_ticket()).unwrap().attributes().tick_action,
            Some(TickAction::from(Operation::Become(expected_after_tick)))
        );
    }

    /// Test [`Move`] acting within the `source` position of a [`Modifier::Composite`].
    #[test]
    fn move_inside_composite_source() {
        let universe = Universe::new();
        let [base, extra] = make_some_blocks();

        let block = extra.clone().with_modifier(Composite::new(
            base.clone().with_modifier(Move {
                direction: Face::PX,
                resolution: R32,
                distance: 10,
                velocity: 10,
                schedule: time::Recurrence::EVERY_TICK,
            }),
            block::CompositeOperator::Over,
        ));

        let expected_after_tick = extra.with_modifier(Composite::new(
            base.with_modifier(Move {
                direction: Face::PX,
                resolution: R32,
                distance: 20,
                velocity: 10,
                schedule: time::Recurrence::EVERY_TICK,
            }),
            block::CompositeOperator::Over,
        ));

        assert_eq!(
            block.evaluate(universe.read_ticket()).unwrap().attributes().tick_action,
            Some(TickAction::from(Operation::Become(expected_after_tick)))
        );
    }
}
