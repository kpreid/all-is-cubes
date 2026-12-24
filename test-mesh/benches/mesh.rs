#![allow(missing_docs)]
#![expect(clippy::unwrap_used, reason = "test")]

use std::hint::black_box;

use criterion::{BatchSize, Criterion, criterion_main};
use rand::RngExt as _;
use rand::SeedableRng as _;

use all_is_cubes::block::{
    self, AIR, Block,
    Resolution::{R4, R16},
};
use all_is_cubes::euclid::point3;
use all_is_cubes::linking::BlockProvider;
use all_is_cubes::math::{Face, GridAab, GridCoordinate, GridPoint, Rgba, u32size};
use all_is_cubes::space::Space;
use all_is_cubes::transaction::{self, Transaction};
use all_is_cubes::universe::{self, Universe};
use all_is_cubes::util::YieldProgress;
use all_is_cubes_content::{DemoBlocks, install_demo_blocks, make_some_voxel_blocks};
use all_is_cubes_render::camera::GraphicsOptions;

use all_is_cubes_mesh as mesh;
use all_is_cubes_mesh::testing::{Allocator, TextureMt as Mt};
use all_is_cubes_mesh::{BlockMesh, BlockMeshes, MeshOptions, SpaceMesh, planar};

criterion_main!(benches);
fn benches() {
    let mut c = Criterion::default().configure_from_args();
    block_mesh_benches(&mut c);
    space_mesh_benches(&mut c);
    #[cfg(feature = "dynamic")]
    dynamic_benches(&mut c);
    analyze_benches(&mut c);
    planar_benches(&mut c);
    if false {
        // highly specialized, omit from default set
        index_benches(&mut c);
    }
}

fn block_mesh_benches(c: &mut Criterion) {
    let mut g = c.benchmark_group("block");
    let options = &MeshOptions::new(&GraphicsOptions::default());

    // Benchmarks are in order from least to most complex blocks.
    // Each one not explicitly marked -fresh/-reuse reuses the BlockMesh value.

    // Exercise the code paths that only apply to resolution 1;
    // all the other benchmarks use larger resolutions.
    g.throughput(criterion::Throughput::Elements(1));
    g.bench_function("r1-fresh", |b| {
        let universe = &mut Universe::new();
        iter_new_block_mesh(
            b,
            universe,
            options,
            &Block::builder().color(Rgba::WHITE).build(),
        );
    });
    g.bench_function("r1-reused", |b| {
        let universe = &mut Universe::new();
        iter_reused_block_mesh(
            b,
            universe,
            options,
            &Block::builder().color(Rgba::WHITE).build(),
        );
    });

    // This block requires texturing but is otherwise trivial.
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("opaque", |b| {
        let universe = &mut Universe::new();
        let block = checkerboard_block(
            universe,
            &[
                block::from_color!(Rgba::BLACK),
                block::from_color!(Rgba::WHITE),
            ],
        );
        iter_new_block_mesh(b, universe, options, &block);
    });

    // Exercise the standard test blocks from `make_some_voxel_blocks`.
    // This is very similar to the "opaque" benchmark but also has light emission.
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("msvb", |b| {
        let universe = &mut Universe::new();
        let [block] = make_some_voxel_blocks(universe);
        iter_new_block_mesh(b, universe, options, &block);
    });

    // Elsewhere this kind of block is called a slab, but “half” is consistent with the
    // terminology of the space mesh benches in this file.
    // Note also that unlike `make_slab()`, `half_space()` is not shrinkwrapping the space
    // — there are empty voxels the analysis is obligated to check.
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("half", |b| {
        let universe = &mut Universe::new();
        let block = Block::builder()
            .voxels_handle(
                R16,
                universe
                    .insert_anonymous(half_space(&block::from_color!(Rgba::WHITE)))
                    .into_weak(),
            )
            .build();
        iter_reused_block_mesh(b, universe, options, &block);
    });

    // The tetrahedron shape is one that has a reasonably complex surface,
    // but spread across many separate planes (so each plane has little work).
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("tetrahedron", |b| {
        let universe = &mut Universe::new();
        let block = tetrahedron_block(universe, R16);
        iter_reused_block_mesh(b, universe, options, &block);
    });

    // The greebly block has very complex surface detail confined to only a few planes.
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("greebly", |b| {
        let universe = &mut Universe::new();
        {
            let mut txn = universe::UniverseTransaction::default();
            pollster::block_on(install_demo_blocks(&mut txn, YieldProgress::noop())).unwrap();
            txn.execute(universe, (), &mut transaction::no_outputs).unwrap();
        }
        let block = &BlockProvider::<DemoBlocks>::using(universe).unwrap()[DemoBlocks::Greebly];
        iter_reused_block_mesh(b, universe, options, block);
    });

    // The empty/opaque checkerboard is the “worst case” for these benchmarks, because it has almost
    // the maximum possible number of vertices and triangles.
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("checker-fresh", |b| {
        let universe = &mut Universe::new();
        let block = checkerboard_block(universe, &[AIR, block::from_color!(Rgba::WHITE)]);
        iter_new_block_mesh(b, universe, options, &block);
    });
    g.bench_function("checker-reused", |b| {
        let universe = &mut Universe::new();
        let block = checkerboard_block(universe, &[AIR, block::from_color!(Rgba::WHITE)]);
        iter_reused_block_mesh(b, universe, options, &block);
    });
}

fn iter_reused_block_mesh(
    b: &mut criterion::Bencher<'_>,
    universe: &Universe,
    options: &MeshOptions<Mt>,
    block: &Block,
) {
    let evaluated = block.evaluate(universe.read_ticket()).unwrap();
    let mut shared_mesh = BlockMesh::<Mt>::default();
    b.iter_batched_ref(
        || (),
        |()| shared_mesh.compute(&evaluated, &Allocator::new(), options),
        BatchSize::SmallInput,
    );
}

fn iter_new_block_mesh(
    b: &mut criterion::Bencher<'_>,
    universe: &Universe,
    options: &MeshOptions<Mt>,
    block: &Block,
) {
    let evaluated = block.evaluate(universe.read_ticket()).unwrap();
    b.iter_batched_ref(
        || (),
        |()| BlockMesh::<Mt>::new(&evaluated, &Allocator::new(), options),
        BatchSize::SmallInput,
    );
}

fn space_mesh_benches(c: &mut Criterion) {
    // OK to share this because none of the universe mutations are inside a benchmark.
    let mut universe = Universe::new();

    let mut g = c.benchmark_group("space");
    let options = MeshOptions::new(&GraphicsOptions::default());
    // The Space and block meshes are not mutated, so we can construct them once.
    // This also ensures we're not timing dropping them.
    let checker_r1_ing = checkerboard_space_bench_setup(
        options.clone(),
        block::from_color!(Rgba::WHITE),
        universe.read_ticket(),
    );
    let checker_tet_ing = checkerboard_space_bench_setup(
        options.clone(),
        tetrahedron_block(&mut universe, R4),
        universe.read_ticket(),
    );
    let checker_transparent_ing = checkerboard_space_bench_setup(
        options.clone(),
        block::from_color!(0.5, 0.5, 0.5, 0.5),
        universe::ReadTicket::stub(),
    );
    let half_ing = SpaceMeshIngredients::new(options, half_space(&block::from_color!(Rgba::WHITE)));

    // Half-full space (i.e. most blocks don't add any surfaces)
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("half-fresh", |b| {
        // This benchmark actually has no use for iter_batched_ref -- it could be
        // iter_with_large_drop -- but I want to make sure any quirks of the measurement
        // are shared between all cases. The same logic applies to the other -fresh benches
        // in this group.
        b.iter_batched_ref(|| (), |()| half_ing.do_new(), BatchSize::SmallInput);
    });
    g.bench_function("half-reused", |b| {
        b.iter_batched_ref(
            || {
                let mut buffer = SpaceMesh::default();
                half_ing.do_compute(&mut buffer);
                buffer
            },
            |buffer: &mut SpaceMesh<Mt>| {
                // As of this writing, this benchmark is really just "what if we don't allocate
                // a new Vec". Later, the buffers will hopefully become cleverer and we'll be
                // able to reuse some work (or at least send only part of the buffer to the GPU),
                // and so this will become a meaningful benchmark of how much CPU time we're
                // spending or saving on that.
                half_ing.do_compute(buffer)
            },
            BatchSize::SmallInput,
        );
    });

    // Checkerboard of resolution-1 blocks
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("checker-r1-fresh", |b| {
        b.iter_batched_ref(|| (), |()| checker_r1_ing.do_new(), BatchSize::SmallInput);
    });
    g.bench_function("checker-r1-reused", |b| {
        b.iter_batched_ref(
            || {
                let mut buffer = SpaceMesh::default();
                checker_r1_ing.do_compute(&mut buffer);
                // Sanity check that we're actually rendering as much as we expect.
                assert_eq!(buffer.vertices().0.len(), 6 * 4 * (16 * 16 * 16) / 2);
                buffer
            },
            |buffer: &mut SpaceMesh<Mt>| checker_r1_ing.do_compute(buffer),
            BatchSize::SmallInput,
        );
    });

    // Checkerboard of tetrahedron blocks.
    // This exercises the case of many vertices per block mesh copied to the space.
    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("checker-tet-fresh", |b| {
        b.iter_batched_ref(|| (), |()| checker_tet_ing.do_new(), BatchSize::SmallInput);
    });
    g.bench_function("checker-tet-reused", |b| {
        b.iter_batched_ref(
            || {
                let mut buffer = SpaceMesh::default();
                checker_tet_ing.do_compute(&mut buffer);
                buffer
            },
            |buffer: &mut SpaceMesh<Mt>| checker_tet_ing.do_compute(buffer),
            BatchSize::SmallInput,
        );
    });

    g.throughput(criterion::Throughput::Elements(16u64.pow(3)));
    g.bench_function("transparent", |b| {
        b.iter_batched_ref(
            || (),
            |()| checker_transparent_ing.do_new(),
            BatchSize::SmallInput,
        );
    });
}

#[cfg(feature = "dynamic")]
fn dynamic_benches(c: &mut Criterion) {
    use all_is_cubes::euclid::{self, vec3};
    use all_is_cubes::math::Cube;
    use all_is_cubes::time;
    use all_is_cubes::universe::Handle;
    use all_is_cubes_mesh::dynamic;
    use all_is_cubes_render::Flaws;
    use all_is_cubes_render::camera::{Camera, ViewTransform, Viewport};

    let mut g = c.benchmark_group("dynamic");
    let graphics_options = GraphicsOptions::default();
    let default_camera = Camera::new(graphics_options, Viewport::with_scale(1.0, [100, 100]));

    g.bench_function("initial-update", |b| {
        let universe = &mut Universe::new();
        let space_handle = universe.insert_anonymous(half_space(&block::from_color!(Rgba::WHITE)));
        b.iter_batched_ref(
            || {
                let csm: dynamic::ChunkedSpaceMesh<Mt, 16> =
                    dynamic::ChunkedSpaceMesh::new(space_handle.to_weak(), Allocator::new(), true);
                csm
            },
            |csm| {
                let info = csm.update(
                    universe.read_ticket(),
                    &default_camera,
                    time::Deadline::Whenever,
                    dynamic::noop_render_data_updater,
                );
                assert_eq!(info.flaws, Flaws::empty()); // should not be unfinished
            },
            BatchSize::LargeInput,
        );
    });

    // Depth sorting performance benches, designed to detect the difference between
    // split and single-struct vertices.
    {
        /// A vertex type that, unlike `BlockVertex`, has less data,
        /// so we can measure the performance impact of reducing the amount of data depth
        /// sorting applies to.
        #[derive(Clone, Copy, Debug, PartialEq)]
        struct PositionOnlyVertex {
            position: mesh::Position,
        }
        impl mesh::Vertex for PositionOnlyVertex {
            // These choices match `BlockVertex`.
            const WANTS_DEPTH_SORTING: bool = true;
            type SecondaryData = mesh::Coloring<!>;
            type TexPoint = !;
            type BlockInst = Cube;

            fn from_block_vertex(
                vertex: mesh::BlockVertex<Self::TexPoint>,
            ) -> (Self, Self::SecondaryData) {
                (
                    Self {
                        position: vertex.position,
                    },
                    vertex.coloring,
                )
            }

            fn instantiate_block(cube: Cube) -> Self::BlockInst {
                cube
            }

            fn instantiate_vertex(&mut self, block: Self::BlockInst) {
                self.position += block.lower_bounds().to_f32().to_vector().cast_unit();
            }

            fn position(&self) -> mesh::Position {
                self.position
            }
        }
        struct PovMt;
        impl mesh::MeshTypes for PovMt {
            type Vertex = PositionOnlyVertex;
            type Alloc = mesh::texture::NoTextures;
            type Tile = !;
        }
        impl dynamic::DynamicMeshTypes for PovMt {
            type RenderData = ();
            const MAXIMUM_MERGED_BLOCK_MESH_SIZE: usize = usize::MAX;
        }

        struct State<'a, Mt: dynamic::DynamicMeshTypes> {
            universe: &'a Universe,
            csm: dynamic::ChunkedSpaceMesh<Mt, 16>,
            camera: Camera,
            pos_step: f64,
        }

        impl<'a, Mt: dynamic::DynamicMeshTypes<Alloc: Send + Sync, Tile: Send + Sync>> State<'a, Mt> {
            fn new(
                universe: &'a Universe,
                space_handle: Handle<Space>,
                camera: Camera,
                allocator: Mt::Alloc,
            ) -> Self {
                let mut csm: dynamic::ChunkedSpaceMesh<Mt, 16> =
                    dynamic::ChunkedSpaceMesh::new(space_handle, allocator, true);
                csm.update(
                    universe.read_ticket(),
                    &camera,
                    time::Deadline::Whenever,
                    dynamic::noop_render_data_updater,
                );
                // TODO: The following assertion was useful to sanity check this benchmark
                // setup, but can no longer be performed.
                //
                // // Note: this number will change if the number of `ViewpointClass`es changes.
                // assert_eq!(
                //     1327104,
                //     csm.chunk(ChunkPos::new(0, 0, 0)).unwrap().mesh().indices().len(),
                //     "mesh is not of the expected complexity"
                // );

                State {
                    csm,
                    universe,
                    camera,
                    pos_step: 0.5,
                }
            }

            // Inner loop of both benchmarks
            fn inner(&mut self) {
                self.pos_step = (self.pos_step + 1.).rem_euclid(16.);
                self.camera.set_view_transform(ViewTransform {
                    rotation: euclid::Rotation3D::around_y(euclid::Angle::frac_pi_2()),
                    // This position must be within the chunk or full depth sorting won't happen.
                    translation: vec3(self.pos_step, 0.5, 0.5),
                });

                let info = self.csm.update(
                    self.universe.read_ticket(),
                    &self.camera,
                    time::Deadline::Whenever,
                    dynamic::noop_render_data_updater,
                );
                assert_ne!(info.depth_sort_info.elements_sorted, 0);
            }
        }

        let universe = &mut Universe::new();
        // transparent block so we cause depth sorting
        let space_handle = universe.insert_anonymous(half_space(&block::from_color!(Rgba::new(
            0.0, 1.0, 0.0, 0.5
        ))));

        // Uses non-split vertices (no secondary data)
        g.bench_function("depth-sort-whole", |b| {
            b.iter_batched_ref(
                || {
                    State::<Mt>::new(
                        universe,
                        space_handle.to_weak(),
                        default_camera.clone(),
                        Allocator::new(),
                    )
                },
                State::inner,
                BatchSize::LargeInput,
            );
        });

        // Uses secondary data
        g.bench_function("depth-sort-split", |b| {
            b.iter_batched_ref(
                || {
                    State::<PovMt>::new(
                        universe,
                        space_handle.to_weak(),
                        default_camera.clone(),
                        mesh::texture::NoTextures,
                    )
                },
                State::inner,
                BatchSize::LargeInput,
            );
        });
    }
    // TODO: Add a test for updates past the initial one
}

/// Benchmarks of the public `analyze` function.
///
/// While this uses public API for independent analysis, it’s primarily intended to study the cost
/// of the analysis that is otherwise happening within `BlockMesh` construction.
fn analyze_benches(c: &mut Criterion) {
    let mut g = c.benchmark_group("analyze");
    let options = &MeshOptions::<Mt>::new(&GraphicsOptions::default());

    // If we add more blocks here, then we should have some kind of shared list with
    // `block_mesh_benches` instead of doing all the setup code separately.

    g.bench_function("tetrahedron", |b| {
        let universe = &mut Universe::new();
        let block = tetrahedron_block(universe, R16);
        let evaluated = block.evaluate(universe.read_ticket()).unwrap();
        b.iter_with_large_drop(|| mesh::Analysis::analyze(&evaluated, options));
    });
}

/// Benchmarks of the [`planar`] algorithm module by itself.
///
/// These benchmarks don’t see overall performance since they do not involve the `analyze` phase
/// or building a `BlockMesh`, but are more sensitive to changes to the `planar` algorithm.
fn planar_benches(c: &mut Criterion) {
    let mut g = c.benchmark_group("planar");

    let extra_vertex_count: u32 = 10000;
    g.throughput(criterion::Throughput::Elements(extra_vertex_count.into()));

    // Generates a square with randomly distributed extra interior vertices.
    // This is an unrealistic benchmark but it's easy to make valid input.
    // TODO: Do randomly-generated holes (corresponding to blocks on a plane) instead.
    g.bench_function("random-solid", |b| {
        let mut triangulator = planar::Triangulator::new();
        let basis = planar::Basis::new(Face::PZ, Face::PX, Face::PY);
        let mut rng = rand_xoshiro::Xoshiro256Plus::seed_from_u64(3887829);
        let rectangle_size = 1000;
        let full_connectivity = planar::Mask::All;

        b.iter_batched_ref(
            || {
                let mut vertices = Vec::with_capacity(u32size(extra_vertex_count) + 4);
                vertices.extend([
                    planar::Vertex {
                        position: point3(0, 0, 0),
                        connectivity: planar::Mask::Fsfp,
                        index: 0,
                    },
                    planar::Vertex {
                        position: point3(0, rectangle_size, 0),
                        connectivity: planar::Mask::Fsbp,
                        index: 1,
                    },
                    planar::Vertex {
                        position: point3(rectangle_size, 0, 0),
                        connectivity: planar::Mask::Bsfp,
                        index: 2,
                    },
                    planar::Vertex {
                        position: point3(rectangle_size, rectangle_size, 0),
                        connectivity: planar::Mask::Bsbp,
                        index: 3,
                    },
                ]);
                vertices.extend((0..extra_vertex_count).map(|i| {
                    // Generate a random point on the plane whose coordinates are at least 1 and at
                    // most rectangle_size - 1, that is, not on the border.
                    let position: GridPoint = GridPoint::new(
                        rng.random_range(1i32..rectangle_size),
                        rng.random_range(1i32..rectangle_size),
                        0,
                    );

                    planar::Vertex {
                        position,
                        connectivity: full_connectivity,
                        index: 10 + i,
                    }
                }));
                vertices.sort_by_key(|vertex| <[i32; 3]>::from(vertex.position));
                vertices.dedup_by_key(|vertex| vertex.position);

                // Allocate a vector for the triangles so that we are realistically putting
                // the data in memory rather than discarding it, but pre-allocate so we are
                // not measuring allocator behavior. The size in practice varies around
                (
                    vertices,
                    Vec::with_capacity(u32size(extra_vertex_count) * 3),
                )
            },
            |(vertices, output)| {
                let () = triangulator
                    .triangulate(
                        basis,
                        vertices.drain(..),
                        |triangle| -> Result<(), mesh::OutOfMemory> {
                            output.push(triangle);
                            Ok(())
                        },
                    )
                    .unwrap();
            },
            BatchSize::LargeInput,
        );
    });
}

fn index_benches(c: &mut Criterion) {
    let mut g = c.benchmark_group("index-cmp");

    // All equal; the cost is in checking.
    let v_16_a = Vec::from_iter(0..=0x1000);
    let v_16_b = Vec::from_iter(0..=0x1000);
    let v_32_a = Vec::from_iter(0..=0x1000);
    let v_32_b = Vec::from_iter(0..=0x1000);
    let i_16_a = mesh::IndexSlice::U16(&v_16_a);
    let i_16_b = mesh::IndexSlice::U16(&v_16_b);
    let i_32_a = mesh::IndexSlice::U32(&v_32_a);
    let i_32_b = mesh::IndexSlice::U32(&v_32_b);

    g.bench_function("16_16", |b| {
        b.iter(|| *black_box(&i_16_a) == *black_box(&i_16_b));
    });
    g.bench_function("32_32", |b| {
        b.iter(|| *black_box(&i_32_a) == *black_box(&i_32_b));
    });
    g.bench_function("16_32", |b| {
        b.iter(|| *black_box(&i_16_a) == *black_box(&i_32_b));
    });
}

// -------------------------------------------------------------------------------------------------
// Helpers, not benches

fn checkerboard_space_bench_setup(
    options: MeshOptions<Mt>,
    block: Block,
    read_ticket: universe::ReadTicket<'_>,
) -> SpaceMeshIngredients {
    SpaceMeshIngredients::new(options, checkerboard_space(&[AIR, block], read_ticket))
}

fn checkerboard_block(universe: &mut Universe, voxels: &[Block; 2]) -> Block {
    Block::builder()
        .voxels_handle(
            R16,
            universe
                .insert_anonymous(checkerboard_space(voxels, universe.read_ticket()))
                .into_weak(),
        )
        .build()
}

fn checkerboard_space(blocks: &[Block; 2], read_ticket: universe::ReadTicket<'_>) -> Space {
    let bounds = GridAab::from_lower_size([0, 0, 0], [16, 16, 16]);
    Space::builder(bounds)
        .read_ticket(read_ticket)
        .build_and_mutate(|m| {
            m.fill(bounds, |p| {
                Some(&blocks[((p.x + p.y + p.z) as usize).rem_euclid(blocks.len())])
            })
        })
        .unwrap()
}

/// Space whose lower half is filled with the block.
fn half_space(block: &Block) -> Space {
    let bounds = GridAab::from_lower_size([0, 0, 0], [16, 16, 16]);
    Space::builder(bounds)
        .build_and_mutate(|m| {
            m.fill_uniform(GridAab::from_lower_size([0, 0, 0], [16, 8, 16]), block)
        })
        .unwrap()
}

/// A block occupied by a tetrahedron extending from the low corner.
fn tetrahedron_block(universe: &mut Universe, resolution: block::Resolution) -> Block {
    let solid = block::from_color!(Rgba::WHITE);
    Block::builder()
        .voxels_fn(resolution, |p| {
            if p.x + p.y + p.z >= GridCoordinate::from(resolution) {
                &AIR
            } else {
                &solid
            }
        })
        .unwrap()
        .build_into(universe)
}

/// Data prepared for a benchmark of [`SpaceMesh::new`] or [`SpaceMesh::compute`].
struct SpaceMeshIngredients {
    space: Space,
    block_meshes: BlockMeshes<Mt>,
    options: MeshOptions<Mt>,
}

impl SpaceMeshIngredients {
    fn new(options: MeshOptions<Mt>, space: Space) -> Self {
        let block_meshes = mesh::block_meshes_for_space(&space.read(), &Allocator::new(), &options);

        SpaceMeshIngredients {
            space,
            block_meshes,
            options,
        }
    }

    fn do_new(&self) -> SpaceMesh<Mt> {
        SpaceMesh::new(
            &self.space.read(),
            self.space.bounds(),
            &self.options,
            &*self.block_meshes,
        )
    }

    fn do_compute(&self, mesh: &mut SpaceMesh<Mt>) {
        SpaceMesh::compute(
            mesh,
            &self.space.read(),
            self.space.bounds(),
            &self.options,
            &*self.block_meshes,
        )
    }
}
