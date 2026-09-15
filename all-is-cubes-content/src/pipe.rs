//! Tools for building pipelines — blocks that are positioned to be connected end-to-end.

use core::num::NonZero;

use hashbrown::HashMap;
use itertools::Itertools as _;

use all_is_cubes::block::{
    self, Block, BlockDef,
    Resolution::{R4, R32},
};
use all_is_cubes::euclid::{point3, vec3};
use all_is_cubes::inv;
use all_is_cubes::math::{Cube, Face, GridAab, GridCoordinate, GridRotation};
use all_is_cubes::op::Operation;
use all_is_cubes::space;
use all_is_cubes::time;
use all_is_cubes::universe::UniverseTransaction;

use crate::{BoxPart, BoxStyle};

// -------------------------------------------------------------------------------------------------

/// A pipe block and definition of what connections it has.
///
/// Create these to describe your pipe blocks, then put them into [`Kit`].
#[allow(clippy::exhaustive_structs)]
#[derive(Clone, Debug, PartialEq)]
pub struct Descriptor {
    /// The pipe block.
    pub block: Block,
    /// Which face of the block is to be connected backward along the pipeline.
    pub from_face: Face,
    /// Which face of the block is to be connected forward along the pipeline.
    pub to_face: Face,
}

/// Complete set of pipe blocks usable to assemble a pipeline using [`Kit::fit()`].
#[derive(Clone, Debug, PartialEq)]
pub struct Kit(
    /// Must be complete (except that there is no such thing as a U-turn pipe).
    HashMap<(Face, Face), Block>,
);

impl Kit {
    /// Take a set of pipe blocks and expand it to include rotations of those blocks.
    ///
    /// One straight and one right-angle pipe is sufficient input to make all possible connections.
    pub fn new_with_rotations(pipes: impl IntoIterator<Item = Descriptor>) -> Self {
        #[inline(never)]
        fn nongeneric(pipes: &mut dyn Iterator<Item = Descriptor>) -> Kit {
            let mut table: HashMap<(Face, Face), Block> = HashMap::new();
            for pipe in pipes {
                // TODO: Allow caller — or the individual pipes — to rank preferred and dispreferred
                // rotations more finely than "prefer IDENTITY".
                for rotation in GridRotation::ALL_BUT_REFLECTIONS {
                    let faces = (
                        rotation.transform(pipe.from_face),
                        rotation.transform(pipe.to_face),
                    );
                    if rotation == GridRotation::IDENTITY {
                        // Unconditionally insert.
                        table.insert(faces, pipe.block.clone().rotate(rotation));
                    } else {
                        // Insert only if we don't have one already.
                        table.entry(faces).or_insert_with(|| pipe.block.clone().rotate(rotation));
                    }
                }
            }
            Kit(table)
        }

        nongeneric(&mut pipes.into_iter())
    }

    /// Rotate and position pipe blocks from `self` to follow `path`.
    ///
    /// The first and last elements of `path` are excluded from the output, and
    /// indicate the starting and ending faces the pipes should connect to.
    ///
    /// `pipes` should contain a straight pipe and a right-angle pipe.
    /// If `pipes` contains multiple elements with the same angle, the one which does not require
    /// rotation will be preferred.
    ///
    /// # Panics
    ///
    /// * Panics if any element of `path` is not adjacent to the previous element.
    /// * Panics if `self` does not contain a pipe shape that is needed.
    #[track_caller]
    pub fn fit(
        &self,
        path: impl IntoIterator<Item = Cube>,
    ) -> impl Iterator<Item = (Cube, &Block)> {
        path.into_iter().tuple_windows().map(|(cube_behind, cube_here, cube_ahead)| {
            let face_behind = Face::from_adjacency(cube_here, cube_behind)
                .expect("path must consist of adjacent cubes");
            let face_ahead = Face::from_adjacency(cube_here, cube_ahead)
                .expect("path must consist of adjacent cubes");
            (cube_here, &self.0[&(face_behind, face_ahead)])
        })
    }

    /// As [`Kit::fit()`], but writes directly to a [`space::Mutation`].
    #[track_caller]
    pub fn fit_mutation(
        &self,
        mutation: &mut space::Mutation<'_, '_>,
        path: impl IntoIterator<Item = Cube>,
    ) -> Result<(), space::SetCubeError> {
        for (cube, block) in self.fit(path) {
            mutation.set(cube, block)?;
        }
        Ok(())
    }
}

// TODO: return value isn't specific enough to be good public API yet
pub(crate) fn make_pipe_blocks(txn: &mut UniverseTransaction) -> (Block, Block) {
    // TODO: Move this to `DemoBlocks`?

    let pipe_corner_material = block::from_color!(0.6, 0.2, 0.2);
    let pipe_side_pattern_material = block::from_color!(0.3, 0.1, 0.1);
    let pipe_side_glass = block::from_color!(0.4, 0.4, 0.4, 0.99);
    let pipe_flow = block::from_color!(1.0, 1.0, 1.0, 0.2);
    let pipe_box_style = BoxStyle::from_fn(|part| {
        if part.is_corner() || part.is_edge() {
            Some(pipe_corner_material.clone())
        } else if part.is_face() && !part.is_on_face(Face::NZ) && !part.is_on_face(Face::PZ) {
            // replaced in actual use
            Some(block::from_color!(0.1, 0.1, 0.1))
        } else {
            None
        }
    });

    let voxels_per_movement_step: GridCoordinate = 4;
    let resolution = R32;
    let pipe_scale = R4;
    let pipe_slots = inv::Ix::from(pipe_scale) * 2 - 1;
    let straight_pipe_box = GridAab::from_lower_upper([11, 11, 0], [21, 21, 32]);
    let animation_hint = block::AnimationHint::replacement(block::AnimationChange::Shape);

    let straight_pipe_voxels_fn = |cube, phase| {
        let Some(part) = BoxPart::from_cube(straight_pipe_box, cube) else {
            return &block::AIR;
        };
        if part.is_face() && !part.is_on_face(Face::NZ) && !part.is_on_face(Face::PZ) {
            // Sides of the pipe get an arrow pattern
            let xy_diamond_radius = (cube.x * 2 - 31).abs().min((cube.y * 2 - 31).abs());
            if (cube.z + xy_diamond_radius + 2).rem_euclid(32) < 12 {
                &pipe_side_pattern_material
            } else {
                &pipe_side_glass
            }
        } else if part == BoxPart::INTERIOR
            && (cube.z - i32::from(phase) * 4).rem_euclid(voxels_per_movement_step * 5)
                < voxels_per_movement_step
        {
            &pipe_flow
        } else {
            pipe_box_style[part].as_ref().unwrap_or(&block::AIR)
        }
    };

    let tick_action = |output_face| {
        block::TickAction {
            operation: Operation::Alt(
                [
                    Operation::MoveInventory {
                        transfer_into_adjacent: Some(output_face),
                    },
                    // This turns failures to move into do-nothing successes.
                    // TODO: there should be a simple empty operation.
                    Operation::Neighbors([].into()),
                ]
                .into(),
            ),
            schedule: time::Recurrence::from_period(NonZero::new(6).unwrap()),
        }
    };

    /// Build the animation from a function of frames.
    fn build_animation(
        txn: &mut UniverseTransaction,
        mut f: impl FnMut(&mut UniverseTransaction, time::Phase) -> Block,
    ) -> Block {
        // frames are offset by 1 so that the frames take effect at the same time as the *effect*
        // of the tick_action. TODO: evidence we need to change how Recurrence works.
        let animation = block::Animation::new(
            (1..60).into_iter().step_by(6).map(|phase| (phase + 1, f(txn, phase))),
        );
        Block::from(txn.insert_anonymous(BlockDef::new_animated(txn.read_ticket(), animation)))
    }

    let straight_pipe = build_animation(txn, |txn, phase| {
        Block::builder()
            .display_name("Pipe")
            .voxels_fn(resolution, |cube| straight_pipe_voxels_fn(cube, phase))
            .unwrap()
            .inventory_config(inv::InvInBlock::new(
                pipe_slots,
                pipe_scale,
                resolution,
                // pipe slots overlap by half to allow a smoothish movement
                [inv::IconRow::new(
                    0..pipe_slots,
                    point3(12, 12, 0),
                    vec3(0, 0, voxels_per_movement_step),
                )],
            ))
            .tick_action(tick_action(Face::PZ))
            .animation_hint(animation_hint)
            .build_txn(txn)
    });

    let elbow_pipe = build_animation(txn, |txn, phase| {
        Block::builder()
            .display_name("Pipe")
            .voxels_fn(resolution, |mut cube| {
                // Bevel-join the pipe so that it connects NZ to NX instead of PZ.
                if cube.x < cube.z {
                    (cube.x, cube.z) = (cube.z, 31 - cube.x);
                }
                straight_pipe_voxels_fn(cube, phase)
            })
            .unwrap()
            .inventory_config(inv::InvInBlock::new(
                pipe_slots,
                pipe_scale,
                R32,
                [
                    inv::IconRow::new(
                        0..(pipe_slots / 2),
                        point3(12, 12, 0),
                        vec3(0, 0, voxels_per_movement_step),
                    ),
                    inv::IconRow::new(
                        (pipe_slots / 2)..pipe_slots,
                        point3(12, 12, 12),
                        vec3(-voxels_per_movement_step, 0, 0),
                    ),
                ],
            ))
            .tick_action(tick_action(Face::NX))
            .animation_hint(animation_hint)
            .build_txn(txn)
    });

    (straight_pipe, elbow_pipe)
}
