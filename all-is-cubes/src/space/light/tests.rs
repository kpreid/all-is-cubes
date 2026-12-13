//! Tests for the behavior of light in a [`Space`].

use std::dbg;

use pretty_assertions::assert_eq;

use super::{LightUpdatesInfo, PackedLight, Priority, data::LightStatus};
use crate::block::{self, AIR, Block};
use crate::listen::{Listen as _, Listener, Log};
use crate::math::{Cube, Face, FaceMap, GridPoint, Rgb, Rgb01, Rgba, rgb_const};
use crate::space::{
    CubeTransaction, GridAab, LightPhysics, SetCubeError, Sky, Space, SpaceChange, SpacePhysics,
};
use crate::time;
use crate::universe::{ReadTicket, Universe};

#[test]
fn initial_value_in_empty_space() {
    let space = Space::builder(GridAab::ORIGIN_CUBE).build();
    std::dbg!(&space);
    assert_eq!(PackedLight::NO_RAYS, space.get_light([0, 0, 0]));
}

#[test]
fn initial_value_in_filled_space() {
    let space = Space::builder(GridAab::ORIGIN_CUBE)
        .filled_with(block::from_color!(Rgba::WHITE))
        .build();
    assert_eq!(PackedLight::OPAQUE, space.get_light([0, 0, 0]));
}

#[test]
fn initial_value_initialized_after_creation() {
    // First, initialize the space empty and without light data.
    // Note that we must use a space bigger than 1x1x1 because
    // the set_physics() will do a fast_evaluate_light(), not just all-Uninitialized.
    let mut space = Space::builder(GridAab::from_lower_size([0, 0, 0], [3, 3, 3]))
        .light_physics(LightPhysics::None)
        .build();
    assert_eq!(PackedLight::ONE, space.get_light([0, 0, 0]));

    // Put a block in it so this is not a trivial case, and activate light.
    space
        .mutate(ReadTicket::stub(), |m| {
            m.set([1, 1, 1], block::from_color!(1.0, 0.0, 0.0, 1.0))
        })
        .unwrap();
    space.set_physics(SpacePhysics {
        light: LightPhysics::Rays {
            maximum_distance: 10,
        },
        ..space.physics().clone()
    });

    // Note: this is pretty specific to the `fast_evaluate_light()` algorithm
    // and will probably break when we improve it.
    assert_eq!(
        space.light.block_sky.in_direction(Face::PY),
        space.get_light([1, 2, 1]),
        "sky above obstacle"
    );
    assert_eq!(
        PackedLight::UNINITIALIZED_AND_BLACK,
        space.get_light([1, 0, 1]),
        "unknown below obstacle"
    );

    // TODO: also test what happens on updates?
}

/// Tests that the values returned from [`Space::get_light()`] on out-of-bounds cubes
/// match the sky, when they should.
#[macro_rules_attribute::apply(crate::util::cartesian_product_test)]
fn out_of_bounds_light_is_sky(
    #[case(opacity_0 = 0.0)]
    #[case(opacity_05 = 0.5)]
    #[case(opacity_1 = 1.0)]
    opacity: f32,
) {
    // TOOD: For more coverage, add a non-opaque block
    let space = Space::builder(GridAab::ORIGIN_CUBE)
        .sky(Sky::Octants([
            Rgb::ONE * 2.0,
            Rgb::ONE * 3.0,
            Rgb::ONE * 5.0,
            Rgb::ONE * 7.0,
            Rgb::ONE * 11.0,
            Rgb::ONE * 13.0,
            Rgb::ONE * 17.0,
            Rgb::ONE * 19.0,
        ]))
        .filled_with(Block::from(Rgba::new(1.0, 0.0, 0.0, opacity)))
        .build();
    for neighboring_cube in space.bounds().expand(FaceMap::splat(2)).interior_iter() {
        if neighboring_cube == Cube::ORIGIN {
            continue;
        }
        assert_eq!(
            space.get_light(neighboring_cube),
            // TODO: This should also be NO_RAYS in the case where it would be NO_RAYS inside the
            // space, that is, when the adjacent cube inside the space is transparent.
            if let Ok(face) = Face::from_adjacency(Cube::ORIGIN, neighboring_cube) {
                space.physics().sky.for_blocks().in_direction(face)
            } else {
                PackedLight::NO_RAYS
            },
            "{neighboring_cube:?}",
        );
    }
}

#[macro_rules_attribute::apply(crate::util::cartesian_product_test)]
fn step(
    #[case(unpaused = false)]
    #[case(paused = true)]
    paused: bool,
) {
    let mut universe = Universe::new();
    let color = Rgb::new(1.0, 0.0, 0.0);
    let space = universe
        .insert(
            "space".into(),
            Space::builder(GridAab::from_lower_upper([0, 0, 0], [3, 1, 1]))
                .sky_color(color)
                .build(),
        )
        .unwrap();
    let sky_light = PackedLight::some(color);

    universe
        .execute_1(
            &space,
            CubeTransaction::replacing(None, Some(block::from_color!(Rgb01::WHITE)))
                .at(Cube::ORIGIN),
        )
        .unwrap();
    // Not changed yet... except for the now-opaque block
    {
        let space = space.read(universe.read_ticket()).unwrap();
        assert_eq!(space.get_light([0, 0, 0]), PackedLight::OPAQUE);
        assert_eq!(space.get_light([1, 0, 0]), PackedLight::NO_RAYS);
        assert_eq!(space.get_light([2, 0, 0]), PackedLight::NO_RAYS);
    }

    let info = universe.step(paused, time::Deadline::Whenever);
    assert_eq!(
        info.space_step.light,
        LightUpdatesInfo {
            total_spaces: 1,
            active_spaces: 1,
            update_count: 1,
            max_update_difference: sky_light.difference_priority(PackedLight::NO_RAYS),
            queue_count: 0,
            max_queue_priority: Priority::MIN
        }
    );

    {
        let space = space.read(universe.read_ticket()).unwrap();
        assert_eq!(space.get_light([0, 0, 0]), PackedLight::OPAQUE); // opaque
        assert_eq!(space.get_light([1, 0, 0]), sky_light); // updated
        assert_eq!(space.get_light([2, 0, 0]), PackedLight::NO_RAYS); // not updated/not relevant
    }
}

#[test]
fn evaluate_light() {
    let mut space = Space::empty_positive(3, 1, 1);
    space
        .mutate(ReadTicket::stub(), |m| {
            assert_eq!(0, m.evaluate_light(0, drop));
            m.set([1, 0, 0], block::from_color!(Rgb01::WHITE))?;
            assert_eq!(2, m.evaluate_light(0, drop));
            assert_eq!(0, m.evaluate_light(0, drop));
            Ok::<(), SetCubeError>(())
        })
        .unwrap();
    // This is just a smoke test, "is it plausible that it's working".
    // Ideally we'd confirm identical results from repeated step() and single evaluate_light().
}

// TODO: test evaluate_light's epsilon parameter

/// There's a special case for setting cubes to opaque. That case must do the usual
/// light update and notification.
#[test]
fn set_cube_opaque_notification() {
    let mut space = Space::empty_positive(1, 1, 1);
    let log: Log<SpaceChange> = Log::new();
    space.listen(log.listener().filter(|change| match change {
        SpaceChange::CubeLight { cube: _ } => Some(change.clone()),
        _ => None,
    }));
    // Self-test that the initial condition is not trivially the answer we're looking for
    assert_ne!(space.get_light([0, 0, 0]), PackedLight::OPAQUE);

    space
        .mutate(ReadTicket::stub(), |m| {
            m.set([0, 0, 0], block::from_color!(Rgb01::WHITE))
        })
        .unwrap();

    assert_eq!(space.get_light([0, 0, 0]), PackedLight::OPAQUE);
    assert_eq!(
        log.drain(),
        [SpaceChange::CubeLight {
            cube: Cube::new(0, 0, 0)
        }]
    );
}

fn light_source_test_space(block: Block) -> Space {
    let mut space = Space::builder(GridAab::from_lower_upper([0, 0, 0], [3, 3, 3]))
        .sky_color(Rgb::ZERO)
        .build();
    space
        .mutate(ReadTicket::stub(), |m| {
            m.set([1, 1, 1], block)?;
            m.evaluate_light(0, drop);
            Ok::<(), SetCubeError>(())
        })
        .unwrap();

    space
}

#[test]
fn light_source_self_illumination_transparent() {
    let light = Rgb::new(0.5, 1.0, 2.0);
    let alpha = 0.125;
    let block = Block::builder()
        .color(Rgba::new(1.0, 0.0, 0.0, alpha)) // irrelevant except maybe for alpha
        .light_emission(light)
        .build();

    let space = light_source_test_space(block);
    assert_eq!(space.get_light([1, 1, 1]), PackedLight::some(light));
}

#[test]
fn light_source_self_illumination_opaque() {
    let light = Rgb::new(0.5, 1.0, 2.0);
    let block = Block::builder()
        .color(Rgba::new(1.0, 1.0, 1.0, 1.0)) // irrelevant except for alpha
        .light_emission(light)
        .build();

    let space = light_source_test_space(block);
    assert_eq!(space.get_light([1, 1, 1]), PackedLight::some(light));
    let adjacents = FaceMap::from_fn(|face| {
        space.get_light(GridPoint::new(1, 1, 1) + face.normal_vector()).value()
    });
    assert_eq!(
        adjacents,
        // TODO: make this test less fragile. The asymmetry isn't even wanted;
        // I think it's probably due to exactly diagonal rays having to make a choice
        // of which neighbors to pass through.
        // Some of the values also differ due to our current choice of discarding
        // light updates with priority 1.
        FaceMap {
            nx: Rgb::new(0.13397168, 0.26794338, 0.53588676),
            ny: Rgb::new(0.1649385, 0.32987696, 0.6597539),
            nz: Rgb::new(0.21763763, 0.43527526, 0.8705506),
            px: Rgb::new(0.13397168, 0.26794338, 0.53588676),
            py: Rgb::new(0.1649385, 0.32987696, 0.6597539),
            pz: Rgb::new(0.21763763, 0.43527526, 0.8705506),
        },
    );
}

/// Check that an animation hint causes a block and its neighbors to be lit even if
/// it isn't visible, to be prepared for changes.
#[test]
fn animation_treated_as_visible() {
    fn eval_mid_block(block: Block) -> [LightStatus; 2] {
        let mut space = Space::empty_positive(3, 3, 3);
        space
            .mutate(ReadTicket::stub(), |m| {
                m.set([1, 1, 1], block)?;
                m.evaluate_light(0, drop);
                Ok::<(), SetCubeError>(())
            })
            .unwrap();

        [
            space.get_light([1, 1, 1]).status(),
            space.get_light([0, 1, 1]).status(),
        ]
    }
    let no_block = eval_mid_block(AIR);
    let visible_block = eval_mid_block(block::from_color!(1.0, 1.0, 1.0, 0.5));
    let invisible_but_animated = eval_mid_block(
        Block::builder()
            .color(Rgba::TRANSPARENT)
            .animation_hint(block::AnimationHint::redefinition(
                block::AnimationChange::Shape,
            ))
            .build(),
    );
    assert_eq!(
        [no_block, visible_block, invisible_but_animated,],
        [
            [LightStatus::NoRays, LightStatus::NoRays],
            [LightStatus::Visible, LightStatus::Visible],
            [LightStatus::Visible, LightStatus::Visible],
        ]
    );
}

#[test]
fn reflectance_is_clamped() {
    let over_unity_block = block::from_color!(16.0, 1.0, 0.0, 1.0);
    let sky_color = rgb_const!(0.5, 0.5, 0.5);
    let space = Space::builder(GridAab::from_lower_size([0, 0, 0], [5, 3, 3]))
        .sky_color(sky_color)
        .build_and_mutate(|m| {
            m.set([1, 1, 1], &over_unity_block).unwrap();
            m.set([3, 1, 1], &over_unity_block).unwrap();
            m.evaluate_light(0, drop);
            Ok(())
        })
        .unwrap();

    let light = space.get_light([2, 1, 1]).value();
    dbg!(light);
    assert!(light.red() <= sky_color.red());
}

/// Helper to construct a space with `LightPhysics` set
fn space_with_light_physics(light: LightPhysics) -> Space {
    Space::builder(GridAab::from_lower_size([0, 0, 0], [1, 1, 1]))
        .physics(SpacePhysics {
            light,
            ..SpacePhysics::default()
        })
        .build()
}

#[test]
fn disabled_light_returns_one_always() {
    assert_eq!(
        space_with_light_physics(LightPhysics::None).get_light([0, 0, 0]),
        PackedLight::ONE
    );
}

#[macro_rules_attribute::apply(crate::util::cartesian_product_test)]
fn update_with_or_without_light_disabled(
    #[case(enabled = true)]
    #[case(disabled = false)]
    enabled: bool,
) {
    let mut universe = Universe::new();
    let mut space = space_with_light_physics(if enabled {
        LightPhysics::default()
    } else {
        LightPhysics::None
    });
    space.light.light_needs_update(Cube::new(0, 0, 0), Priority::UNINIT);
    universe.insert("space".into(), space).unwrap();
    assert_eq!(
        universe.step(false, time::Deadline::Whenever).space_step.light,
        LightUpdatesInfo {
            total_spaces: 1,
            active_spaces: enabled.into(),
            update_count: enabled.into(),
            ..LightUpdatesInfo::default()
        }
    );
}

// TODO: test sky light propagation onto blocks after quiescing

// TODO: test a single semi-transparent block will receive and diffuse light
