use alloc::boxed::Box;
use core::fmt;

use exhaust::Exhaust;
use noise_functions::Noise as _;
use rand::{RngExt as _, SeedableRng as _};

/// Acts as polyfill for float methods
#[cfg(not(feature = "std"))]
#[allow(unused_imports)]
use num_traits::float::Float as _;

use all_is_cubes::arcstr;
use all_is_cubes::block::{
    self, AIR, Block, BlockAttributes, Primitive,
    Resolution::{self, R16},
};
use all_is_cubes::euclid::{Point2D, point2, vec3};
use all_is_cubes::linking::{BlockModule, BlockProvider, DefaultProvision, GenError, InGenError};
use all_is_cubes::math::{
    Cube, FreeVector, GridAab, GridCoordinate, GridRotation, GridVector, Rgb, Rgb01, ZeroOne,
    chebyshev_length, ps32, zo32,
};
use all_is_cubes::sound;
use all_is_cubes::space::{self, SetCubeError, Sky};
use all_is_cubes::universe::{ReadTicket, UniverseTransaction};
use all_is_cubes::util::YieldProgress;

use crate::alg::{NoiseExt as _, array_of_random, scale_color, voronoi_pattern_stretch};
use crate::{palette, tree};

// -------------------------------------------------------------------------------------------------

/// Names for blocks assigned specific roles in generating outdoor landscapes.
///
/// TODO: This is probably too specific to be useful in the long term; call it a
/// placeholder.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq, Exhaust)]
#[exhaust(factory_is_self)]
#[non_exhaustive]
#[allow(missing_docs)]
pub enum LandscapeBlocks {
    Grass,
    GrassBlades {
        height: GrassHeight,
    },
    Dirt,
    Stone,
    /// Half a tree part; composite it with another one to make a log/branch.
    Log(tree::TreeGrowth),
    Leaves(tree::TreeGrowth),
}

#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq, Exhaust, strum::IntoStaticStr)]
#[exhaust(factory_is_self)]
#[non_exhaustive]
#[allow(missing_docs)]
#[repr(u8)]
pub enum GrassHeight {
    H1 = 1,
    H2 = 2,
    H3 = 3,
    H4 = 4,
    H5 = 5,
    H6 = 6,
    H7 = 7,
    H8 = 8,
}

/// Combines a [`GrassHeight`] with eight rotations/reflections to add more variety
/// in the same number of block definitions.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq, Exhaust)]
#[exhaust(factory_is_self)]
pub(crate) struct GrassHeightAndRot {
    height: GrassHeight,
    /// This should only be a rotation that doesn't affect the Y axis.
    rotation: GrassRotation,
}

/// Subset of [`GridRotation`] that doesn't affect the Y axis.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq, Exhaust)]
#[exhaust(factory_is_self)]
#[allow(clippy::upper_case_acronyms)]
pub(crate) enum GrassRotation {
    RXYZ,
    RxYZ,
    RXYz,
    RxYz,
    RZYX,
    RzYX,
    RZYx,
    RzYx,
}

/// Builds on [`LandscapeBlocks`] to include rotated grass blocks.
///
/// In the future this might include other pre-composed blocks, like perhaps
/// “this grass with this flower in it” or something.
#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq, Exhaust)]
#[exhaust(factory_is_self)]
pub(crate) enum LandscapeBlocksAndVariants {
    Base(LandscapeBlocks),
    Grass(GrassHeightAndRot),
}

// -------------------------------------------------------------------------------------------------

impl GrassHeight {
    fn from_int(i: u8) -> Option<Self> {
        match i {
            0 => None,
            1 => Some(Self::H1),
            2 => Some(Self::H2),
            3 => Some(Self::H3),
            4 => Some(Self::H4),
            5 => Some(Self::H5),
            6 => Some(Self::H6),
            7 => Some(Self::H7),
            _ => Some(Self::H8), // clamped high
        }
    }
}

impl GrassRotation {
    fn from_int(i: u8) -> Self {
        match i.rem_euclid(8) {
            0 => Self::RXYZ,
            1 => Self::RxYZ,
            2 => Self::RXYz,
            3 => Self::RxYz,
            4 => Self::RZYX,
            5 => Self::RzYX,
            6 => Self::RZYx,
            _ => Self::RzYx,
        }
    }
}

impl From<GrassRotation> for GridRotation {
    fn from(value: GrassRotation) -> Self {
        match value {
            GrassRotation::RXYZ => GridRotation::RXYZ,
            GrassRotation::RxYZ => GridRotation::RxYZ,
            GrassRotation::RXYz => GridRotation::RXYz,
            GrassRotation::RxYz => GridRotation::RxYz,
            GrassRotation::RZYX => GridRotation::RZYX,
            GrassRotation::RzYX => GridRotation::RzYX,
            GrassRotation::RZYx => GridRotation::RZYx,
            GrassRotation::RzYx => GridRotation::RzYx,
        }
    }
}

impl fmt::Display for LandscapeBlocks {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            LandscapeBlocks::Grass => write!(f, "grass"),
            &LandscapeBlocks::GrassBlades { height } => {
                write!(f, "grass-blades/{}", height as u8)
            }
            LandscapeBlocks::Dirt => write!(f, "dirt"),
            LandscapeBlocks::Stone => write!(f, "stone"),
            LandscapeBlocks::Log(growth) => write!(f, "log/{growth}"),
            LandscapeBlocks::Leaves(growth) => write!(f, "leaves/{growth}"),
        }
    }
}

impl BlockModule for LandscapeBlocks {
    fn namespace() -> &'static str {
        "all-is-cubes/landscape"
    }
}

/// Provides a bland instance of [`LandscapeBlocks`] with single color blocks.
impl DefaultProvision<Block> for LandscapeBlocks {
    fn module_default(self) -> Block {
        fn color_and_name(color: Rgb01, name: &'static str) -> Block {
            Block::builder().display_name(name).color(color.with_alpha_one()).build()
        }

        fn blades() -> Block {
            Block::builder()
                .display_name("Grass Blades")
                .color(palette::GRASS.with_alpha(zo32(0.1)))
                .collision(block::Collision::None)
                .build()
        }

        use LandscapeBlocks::*;
        match self {
            Grass => color_and_name(palette::GRASS, "Grass"),
            GrassBlades { height: _ } => blades(),
            Dirt => color_and_name(palette::DIRT, "Dirt"),
            Stone => color_and_name(palette::STONE, "Stone"),
            Log(g) => color_and_name(
                palette::TREE_BARK
                    * ZeroOne::<f32>::new_clamped(0.8 + (8. - g.radius() as f32) * 0.1),
                "Wood",
            ),

            Leaves(_g) => color_and_name(palette::TREE_LEAVES, "Leaves"),
        }
    }
}

/// Construct blocks for [`LandscapeBlocks`] with some detail and add block definitions to the universe.
///
/// This is an async function for the sake of cancellation and optional cooperative
/// multitasking. It may be blocked on from a synchronous context.
//---
// TODO: Apply the "make the inner function non-async" pattern, like we did for install_demo_blocks,
// but we need to make `voronoi_pattern()` owning to achieve that.
pub async fn install_landscape_blocks(
    txn: &mut UniverseTransaction,
    resolution: Resolution,
    progress: YieldProgress,
) -> Result<(), GenError> {
    use LandscapeBlocks::*;
    let colors = BlockProvider::<LandscapeBlocks>::default();
    let rng = &mut rand_xoshiro::Xoshiro256Plus::seed_from_u64(123890483921742);

    let mut grass_blade_atom = colors[GrassBlades {
        height: GrassHeight::H4,
    }]
    .clone();
    // TODO: easier way to do this?
    if let Primitive::Atom(atom) = grass_blade_atom.primitive_mut() {
        atom.color = atom.color.to_rgb().with_alpha_one();
        atom.collision = block::Collision::None;
    }

    let blade_color_noise = array_of_random(
        resolution,
        0x2e240365,
        core::ops::RangeInclusive::from(-1.0..=1.0),
        move |value| value * 0.12 + 1.0,
    );
    let overhang_noise = array_of_random(
        resolution,
        0x0,
        core::ops::RangeInclusive::from(-1.0..=1.0),
        |value| value * 2.5 + f64::from(resolution) * 0.75,
    );
    let blade_noise = noise_functions::OpenSimplex2.seed(0x7af8c181).mul(0.3);

    // boxed to avoid the async fn future being huge
    let stone_points: Box<[_; 240]> = boxed_array_from_fn(|_| {
        (
            Cube::ORIGIN.aab().random_point(rng),
            scale_color(
                colors[Stone].clone(),
                rng.random_range(core::ops::Range::from(0.9..1.1)),
                0.02,
            ),
        )
    });
    let stone_pattern =
        voronoi_pattern_stretch(resolution, true, vec3(1.0, 2.0, 1.0), &*stone_points);

    // TODO: give dirt a palette of varying hue and saturation
    let dirt_points: Box<[_; 1024]> = boxed_array_from_fn(|_| {
        (
            Cube::ORIGIN.aab().random_point(rng),
            scale_color(
                colors[Dirt].clone(),
                rng.random_range(core::ops::Range::from(0.9..1.1)),
                0.02,
            ),
        )
    });
    let dirt_pattern =
        voronoi_pattern_stretch(resolution, true, FreeVector::splat(1.0), &*dirt_points);

    let grass_sound = sound::Ambient::noise_at_frequency(ps32(0.01), ps32(2000.0));

    let attributes_from = |block: &Block| -> Result<BlockAttributes, InGenError> {
        Ok(block
            .evaluate(ReadTicket::stub())
            .map_err(InGenError::other)?
            .attributes()
            .clone())
    };

    BlockProvider::<LandscapeBlocks>::new(progress, |key| {
        let grass_blades = |txn, height: GrassHeight| -> Result<Block, InGenError> {
            let height_index = height as GridCoordinate - 1;
            // give each grass variant a different portion of the noise array
            let noise_section = GridVector::new(
                height_index.rem_euclid(2),
                height_index.div_euclid(2).rem_euclid(2),
                height_index.div_euclid(4).rem_euclid(2),
            ) * GridCoordinate::from(resolution);

            Ok(Block::builder()
                .attributes(attributes_from(&grass_blade_atom)?)
                .ambient_sound(grass_sound.clone())
                .display_name(arcstr::format!("Grass Blades {}", height as u8))
                .voxels_fn(resolution, |cube| {
                    let mut cube_for_lookup = cube;
                    cube_for_lookup.y = 0;
                    cube_for_lookup += noise_section;

                    let blade_noise_value = blade_noise.sample3(
                        cube_for_lookup
                            .center()
                            .to_f32()
                            .to_vector()
                            .component_mul(vec3(1.0, 0.1, 1.0)),
                    ) * (f32::from(resolution) * 1.7)
                        + (f32::from(resolution) * -0.4);

                    if ((cube.y - height_index) as f32) < blade_noise_value {
                        scale_color(grass_blade_atom.clone(), blade_color_noise[cube], 0.02)
                    } else {
                        AIR
                    }
                })?
                .build_txn(txn))
        };

        Ok(match key {
            Stone => Block::builder()
                .attributes(attributes_from(&colors[Stone])?)
                .ambient_sound(sound::Ambient::noise_at_frequency(ps32(0.5), ps32(20.0)))
                .voxels_fn(resolution, &stone_pattern)?
                .build_txn(txn),

            Grass => Block::builder()
                .attributes(attributes_from(&colors[Grass])?)
                .ambient_sound(grass_sound.clone())
                .voxels_fn(resolution, |cube| {
                    if f64::from(cube.y) >= overhang_noise[Cube { y: 0, ..cube }] {
                        scale_color(colors[Grass].clone(), blade_color_noise[cube], 0.02)
                    } else {
                        dirt_pattern(cube).clone()
                    }
                })?
                .build_txn(txn),

            GrassBlades { height } => grass_blades(txn, height)?,

            Dirt => Block::builder()
                .attributes(attributes_from(&colors[Dirt])?)
                .voxels_fn(resolution, &dirt_pattern)?
                .build_txn(txn),

            key @ Log(growth) => {
                let resolution = R16;
                let mid = GridCoordinate::from(resolution) / 2;
                let radius = growth as GridCoordinate;
                let trunk_box = GridAab::from_lower_upper(
                    [mid - radius, 0, mid - radius],
                    [mid + radius, mid + radius, mid + radius],
                );
                let color_block = &colors[key];
                let bark_points: Box<[_; 480]> = boxed_array_from_fn(|_| {
                    (
                        Cube::ORIGIN.aab().random_point(rng),
                        scale_color(
                            color_block.clone(),
                            rng.random_range(core::ops::Range::from(0.6..1.5)),
                            0.2,
                        ),
                    )
                });
                let bark_pattern =
                    voronoi_pattern_stretch(resolution, true, vec3(16.0, 4.0, 16.0), &*bark_points);
                Block::builder()
                    .attributes(attributes_from(color_block)?)
                    .voxels_fn(resolution, |cube| {
                        if trunk_box.contains_cube(cube) {
                            // TODO: separate bark from inner wood
                            bark_pattern(cube)
                        } else {
                            &AIR
                        }
                    })?
                    .build_txn(txn)
            }

            key @ Leaves(growth) => Block::builder()
                .attributes(attributes_from(&colors[key])?)
                .ambient_sound(grass_sound.clone())
                .voxels_fn(resolution, |cube| {
                    // Distance this cube is from the center.
                    // TODO: This is the same computation as done by square_radius() but
                    // not with the same output. Can we share some logic there?
                    // Or add a helpful method on GridAab?
                    let radius_vec = cube
                        .lower_bounds()
                        .to_vector()
                        .map(|c| (c * 2 + 1 - GridCoordinate::from(resolution)).abs() / 2 + 1);
                    let radius = chebyshev_length(radius_vec);

                    let signed_distance_from_edge = radius - growth.radius();
                    let unit_scale_distance =
                        f64::from(signed_distance_from_edge) / f64::from(growth.radius());

                    if unit_scale_distance <= 1.0
                        && !rng.random_bool(
                            ((unit_scale_distance * 4.0).powi(2) / 2.0 + 0.5).clamp(0., 1.),
                        )
                    {
                        &colors[key]
                    } else {
                        &AIR
                    }
                })?
                .build_txn(txn),
        })
    })
    .await?
    .install(ReadTicket::stub(), txn)?;
    Ok(())
}

/// Creates a [`BlockProvider<LandscapeBlocksAndVariants>`] by generating the variants from the
/// given [`LandscapeBlocks`].
#[optimize(size)]
pub(crate) fn create_landscape_blocks_and_variants(
    blocks: &BlockProvider<LandscapeBlocks>,
) -> BlockProvider<LandscapeBlocksAndVariants> {
    BlockProvider::new_sync(|key| match key {
        LandscapeBlocksAndVariants::Base(base) => blocks[base].clone(),
        LandscapeBlocksAndVariants::Grass(GrassHeightAndRot { height, rotation }) => {
            blocks[LandscapeBlocks::GrassBlades { height }].clone().rotate(rotation.into())
        }
    })
}

// -------------------------------------------------------------------------------------------------

/// Returns a function which, given cubes in some region, produces a grass-covered stone terrain
/// which has its solid surface at exactly y = 0.
///
/// This function can be used with [`fill_with_height_function()`].
pub(crate) fn grass_covered_stone_terrain_function<'b>(
    blocks: &'b BlockProvider<LandscapeBlocksAndVariants>,
) -> impl Fn(Cube, &()) -> Option<&'b Block> {
    let grass_at = grass_placement_function(0x21b5cc6b);

    move |y_rel_cube, ()| {
        use LandscapeBlocks::*;
        use LandscapeBlocksAndVariants::{Base, Grass};
        let altitude = y_rel_cube.y;
        Some(if altitude > 0 {
            return None;
        } else if altitude == 0 {
            if let Some(grass) = grass_at(y_rel_cube) {
                &blocks[Grass(grass)]
            } else {
                &AIR
            }
        } else if altitude == -1 {
            &blocks[Base(LandscapeBlocks::Grass)]
        } else if altitude == -2 {
            &blocks[Base(Dirt)]
        } else {
            &blocks[Base(Stone)]
        })

        // TODO: Add various decorations on the ground. And trees.
    }
}

/// Fill space with a terrain or other “height map” shape.
///
/// * `region` is the region filled.
/// * `height_function` is a function of the [`Cube`] X and Z coordinates (lower corner coordinates)
///   within the region, which returns the vertical displacement at this position, and an auxiliary
///   value which `block_function` may use.
/// * `block_function` defines what blocks to place, given cube positions **displaced vertically**
///   by the output of `height_function`.
pub(crate) fn fill_with_height_function<'b, Aux>(
    m: &mut space::Mutation<'_, '_>,
    region: GridAab,
    height_function: impl Fn(Point2D<GridCoordinate, Cube>) -> (GridCoordinate, Aux),
    block_function: impl Fn(Cube, &Aux) -> Option<&'b Block>,
) -> Result<(), SetCubeError> {
    // We don't use region.interior_iter() because we want to call the height function once per
    // (x, z) pair, not once per cube.
    for x in region.x_range() {
        for z in region.z_range() {
            let (surface_y, aux) = height_function(point2(x, z));
            for y in region.y_range() {
                if let Some(block) = block_function(Cube::new(x, y - surface_y, z), &aux) {
                    m.set(Cube::new(x, y, z), block)?;
                }
            }
        }
    }
    Ok(())
}

/// Returns a noise function that can be used to decide where to place grass blades.
pub(crate) fn grass_placement_function(seed: u32) -> impl Fn(Cube) -> Option<GrassHeightAndRot> {
    let grass_noise = noise_functions::OpenSimplex2
        .seed(seed.cast_signed())
        .mul(15.0) // height variation
        .add(1.0) // grass rather than nongrass
        .frequency(0.125);

    move |cube| {
        let noise_value = grass_noise.at_cube(cube);
        Some(GrassHeightAndRot {
            height: GrassHeight::from_int(noise_value as u8)?,
            // use the low bits of the float as basically random
            rotation: GrassRotation::from_int(noise_value.to_le_bytes()[0]),
        })
    }
}

/// Sky whose lower half pretends to be a grassy plane.
pub(crate) fn sky_with_grass(sky_color: Rgb) -> Sky {
    let ground = palette::GRASS.with_alpha_one().reflect(sky_color);
    Sky::Octants([
        ground, ground, sky_color, sky_color, //
        ground, ground, sky_color, sky_color, //
    ])
}

fn boxed_array_from_fn<T, const N: usize>(f: impl FnMut(usize) -> T) -> Box<[T; N]> {
    match (0..N).into_iter().map(f).collect::<alloc::vec::Vec<_>>().try_into() {
        Ok(boxed_array) => boxed_array,
        Err(_) => unreachable!(),
    }
}

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use all_is_cubes::space::Space;
    use alloc::vec::Vec;
    use pretty_assertions::assert_eq;

    // Tests the cooperation of [`fill_with_height_function()`] and
    // [`grass_covered_stone_terrain_function()`] to produce the correct surface height.
    #[test]
    fn heights() {
        use GrassHeight::H1;
        use LandscapeBlocks::*;
        use LandscapeBlocksAndVariants::Base;

        let blocks = create_landscape_blocks_and_variants(&BlockProvider::default());
        let bounds = GridAab::from_lower_size([0, 100, 0], [2, 4, 1]);

        let space = Space::builder(bounds)
            .build_and_mutate(|m| {
                fill_with_height_function(
                    m,
                    bounds,
                    |xz| (xz.x + 102, ()),
                    grass_covered_stone_terrain_function(&blocks),
                )
            })
            .unwrap();

        assert_eq!(
            space
                .extract::<Vec<Block>, _>(bounds, |e| e.block_data().block().clone())
                .as_linear(),
            [
                blocks[Base(Dirt)].clone(),                       // [0, 100, 0]
                blocks[Base(Grass)].clone(),                      // [0, 101, 0]
                blocks[Base(GrassBlades { height: H1 })].clone(), // [0, 102, 0]
                AIR,                                              // [0, 103, 0]
                blocks[Base(Stone)].clone(),                      // [1, 100, 0]
                blocks[Base(Dirt)].clone(),                       // [1, 101, 0]
                blocks[Base(Grass)].clone(),                      // [1, 102, 0]
                blocks[Base(GrassBlades { height: H1 })].clone(), // [1, 103, 0]
            ]
        );
    }
}
