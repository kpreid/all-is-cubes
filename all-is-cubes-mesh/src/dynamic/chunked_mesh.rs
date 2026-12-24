use alloc::vec::Vec;
use core::fmt;
use core::mem;

use descriptive_unwrap::OptionExt as _;
use hashbrown::hash_map::Entry;
use indoc::indoc;
use ordered_float::NotNan;
#[cfg(feature = "auto-threads")]
use rayon::iter::{ParallelBridge, ParallelIterator as _};

use all_is_cubes::chunking::{ChunkChart, ChunkPos, cube_to_chunk, point_to_chunk};
use all_is_cubes::euclid::{Box3D, Point3D, Translation3D, point3};
use all_is_cubes::listen::{self, Listen as _};
use all_is_cubes::math::lines::Wireframe as _;
use all_is_cubes::math::{
    Aab, Cube, Face, FreeCoordinate, FreePoint, GridAab, GridCoordinate, OctantMask, lines,
    rgba_const,
};
#[cfg(feature = "rerun")]
use all_is_cubes::rerun_glue as rg;
use all_is_cubes::space::{BlockIndex, Space, SpaceChange};
use all_is_cubes::time::{self, Duration, TimeStats};
use all_is_cubes::universe::{Handle, ReadTicket};
use all_is_cubes::util::{ConciseDebug, Fmt, Refmt, StatusText};
use all_is_cubes_render::{Flaws, camera::Camera};

use crate::dynamic::blocks::InstanceMesh;
use crate::dynamic::chunk::ChunkTodoState;
use crate::dynamic::{self, ChunkMesh, ChunkTodo, DynamicMeshTypes};
use crate::heap::HeapUsage as _;
use crate::{Aabb, DepthSortInfo, DepthSortResult, MeshOptions, MeshRel, ViewpointClass};

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests;

// -------------------------------------------------------------------------------------------------

/// The large-scale and updatable form of [`SpaceMesh`]: subdivides a [`Space`] into
/// [chunks](all_is_cubes::chunking) which are individually recomputed as the space changes or
/// its contained blocks do.
///
/// Each chunk, a [`ChunkMesh`], owns a data value of type `M::RenderData`, which is
/// initialized using [`Default`]. This value may be a reference to a corresponding
/// GPU buffer, for example. It will usually need to be an [`Option`] of something.
///
/// Additionally, to allow instanced rendering of complex blocks that would be overly large
/// if repeatedly copied into chunk meshes, render data is maintained for each individual block
/// that chunks may decide to omit from their meshes; it is accessed through
/// [`block_instance_mesh()`](Self::block_instance_mesh).
///
/// [`ChunkedSpaceMesh`] manages all this data but does not demand a particular sequence of
/// rendering operations; it is your responsibility to render the chunk meshes and instances which
/// you can obtain by calling one of the iteration methods.
///
/// [`SpaceMesh`]: crate::SpaceMesh
#[derive(Debug)] // TODO: loosen trait bounds with manual impl
pub struct ChunkedSpaceMesh<M, const CHUNK_SIZE: GridCoordinate>
where
    M: DynamicMeshTypes,
{
    space: Handle<Space>,

    /// Dirty flags listening to `space`.
    todo: listen::StoreLock<CsmTodo<CHUNK_SIZE>>,

    block_meshes: dynamic::VersionedBlockMeshes<M>,

    /// Invariant: the set of present chunks (keys here) is the same as the set of keys
    /// in `todo.read().unwrap().chunks`.
    chunks: hashbrown::HashMap<ChunkPos<CHUNK_SIZE>, ChunkMesh<M, CHUNK_SIZE>>,

    /// Resized as needed upon each [`Self::update()`].
    chunk_chart: ChunkChart<CHUNK_SIZE>,

    /// The chunk in which the last [`Camera`] provided is located.
    view_chunk: ChunkPos<CHUNK_SIZE>,

    /// Bounding box of view positions in which [`Self::update()`] does not need to repeat any
    /// view-dependent work (it only needs to account for changes in `self.space`)
    /// and need not be called again.
    ///
    /// This box is computed from the current view chunk and the depth sorting requirements.
    eye_region: EyeRegion,

    /// Whether we have not yet installed the listener on `self.space`.
    install_listener: bool,

    /// True until we have meshed all chunks at least once.
    /// During this period, we prioritize chunks (with placeholder block meshes) over
    /// block meshes, to get a sketch of the world up faster.
    startup_chunks_only: bool,

    /// The [`MeshOptions`] specified by the last [`Camera`] provided.
    last_mesh_options: Option<MeshOptions<M>>,

    /// Most recent time at which we reset to no data.
    zero_time: time::Instant,
    /// Earliest time prior to `zero_time` at which we finished everything in the queues.
    complete_time: Option<time::Instant>,

    #[cfg(feature = "rerun")]
    rerun_destination: all_is_cubes::rerun_glue::Destination,
}

impl<M, const CHUNK_SIZE: GridCoordinate> ChunkedSpaceMesh<M, CHUNK_SIZE>
where
    M: DynamicMeshTypes,
{
    /// Constructs a new [`ChunkedSpaceMesh`] that will maintain a mesh representation of
    /// the contents of the given space, within a requested viewing distance (specified
    /// later).
    ///
    /// If `interactive` is true, will prioritize getting a rough view of the world over
    /// a fully detailed one, by using placeholder block meshes on the first pass.
    pub fn new(space: Handle<Space>, texture_allocator: M::Alloc, interactive: bool) -> Self {
        Self {
            space,
            todo: listen::StoreLock::new(CsmTodo::initially_dirty()),
            block_meshes: dynamic::VersionedBlockMeshes::new(texture_allocator),
            chunks: Default::default(),
            chunk_chart: ChunkChart::new(0.0),
            view_chunk: ChunkPos(Cube::new(0, 0, 0)),
            eye_region: EyeRegion::EMPTY,
            install_listener: true,
            startup_chunks_only: interactive,
            last_mesh_options: None,
            zero_time: time::Instant::now(),
            complete_time: None,
            #[cfg(feature = "rerun")]
            rerun_destination: Default::default(),
        }
    }

    /// Returns the handle to the [`Space`] this watches.
    pub fn space(&self) -> &Handle<Space> {
        &self.space
    }

    /// Returns a [`ChunkChart`] for the view distance used by the most recent [`Self::update()`].
    pub fn chunk_chart(&self) -> &ChunkChart<CHUNK_SIZE> {
        &self.chunk_chart
    }

    /// Iterates over all [`ChunkMesh`]es owned by this [`ChunkedSpaceMesh`], in arbitrary order.
    pub fn iter_chunks(&self) -> impl Iterator<Item = &ChunkMesh<M, CHUNK_SIZE>> {
        self.chunks.values()
    }

    /// Iterates over the [`ChunkMesh`]es that are in view from the given camera,
    /// in front-to-back order. (Use `.rev()` to iterate in back-to-front order.)
    ///
    /// Uses `camera`'s position, rotation, and options to decide which chunks to return.
    pub fn iter_in_view(
        &self,
        camera: &Camera,
    ) -> impl DoubleEndedIterator<Item = InViewChunkRef<'_, M, CHUNK_SIZE>> {
        self.chunk_chart
            .chunks(self.view_chunk(), camera.view_direction_mask())
            .filter_map(|pos| {
                let chunk = self.chunk(pos)?;
                let item = InViewChunkRef {
                    chunk,
                    // TODO: distinguish between opaque in view and transparent in view
                    // so callers can benefit from our tracking of that distinction.
                    mesh_in_view: chunk.mesh_local_bounding_box().all().is_some_and(|local_bb| {
                        camera.aab_in_view(
                            // TODO: make this more coordinate-space-type-safe
                            local_bb.translate(chunk.mesh_origin().to_vector().cast_unit()),
                        )
                    }),
                    instances_in_view: chunk
                        .block_instances_bounding_box()
                        .is_some_and(|bb| camera.aab_in_view(bb)),
                };
                (item.mesh_in_view || item.instances_in_view).then_some(item)
            })
    }

    /// Retrieves a [`ChunkMesh`] for the specified chunk position, if one exists.
    ///
    /// Call this while drawing, after [`Self::update()`] has updated/created chunks.
    pub fn chunk(&self, position: ChunkPos<CHUNK_SIZE>) -> Option<&ChunkMesh<M, CHUNK_SIZE>> {
        self.chunks.get(&position)
    }

    /// Retrieves the mesh for a block which should be rendered according to
    /// [`ChunkMesh::block_instances()`].
    ///
    /// If this returns [`None`], then the block is not a candidate for instanced rendering
    /// and the index should never appear in `block_instances()`.
    pub fn block_instance_mesh(&self, block_index: BlockIndex) -> Option<&InstanceMesh<M>> {
        self.block_meshes
            .meshes
            .get(usize::from(block_index))
            .and_then(|vbm| vbm.data.instanced_mesh())
    }

    /// Calculates how many [`ChunkMesh::block_instances()`] are present in chunks visible from the
    /// camera.
    //---
    // TODO(instancing): wgpu needs this, but do we really want to offer this canned?
    // Can we have a better API?
    pub fn count_block_instances(&self, camera: &Camera) -> usize {
        let Some(view_chunk) = point_to_chunk(camera.view_position()) else {
            return 0;
        };

        self.chunk_chart
            .chunks(view_chunk, camera.view_direction_mask())
            .filter_map(|pos| self.chunks.get(&pos))
            .flat_map(|chunk| chunk.block_instances.iter())
            .map(|(_, instance_cubes)| instance_cubes.len())
            .sum()
    }

    /// Recompute meshes of blocks that need it and the nearest chunks that need it.
    ///
    /// * `camera`'s view position is used to choose what to update and for depth
    ///   sorting; its graphics options are used for triangulation and view distance.
    /// * `deadline` is the approximate time at which this should stop.
    /// * `render_data_updater` is called for every re-meshed or depth-sorted chunk or block.
    ///   It may be called concurrently from multiple threads.
    ///
    /// Returns performance information and the chunk the camera is located in.
    /// Consider also calling [`ChunkedSpaceMesh::state_info()`] for additional info.
    pub fn update<F>(
        &mut self,
        read_ticket: ReadTicket<'_>,
        camera: &Camera,
        deadline: time::Deadline,
        render_data_updater: F,
    ) -> CsmUpdateInfo
    where
        F: Fn(dynamic::RenderDataUpdate<'_, M>) + Send + Sync,
    {
        // if deadline == time::Deadline::Whenever {
        //     // If we have time, don't bother with the startup pass.
        //     // TODO: This might be papering over a bug where the second pass wouldn't
        //     // finish the job like it should; but in any case it's the right choice for
        //     // overall performance. We can check for the bug by passing a very long
        //     // non-Whenever deadline.
        //     self.startup_chunks_only = false;
        // }

        let was_startup_chunks_only = self.startup_chunks_only;
        let (mut info1, timed_out) =
            self.update_once(read_ticket, camera, deadline, &render_data_updater);

        // If the first pass did not finish and was startup_chunks_only, try again.
        if was_startup_chunks_only && !timed_out && info1.flaws.contains(Flaws::OUT_OF_TIME) {
            let (info2, _) = self.update_once(read_ticket, camera, deadline, &render_data_updater);
            info1.add_second_pass(info2);

            info1
        } else {
            info1
        }
    }

    /// Internal part of [`Self::update()`].
    ///
    /// Boolean return indicates whether it exited early due to timeout rather than
    /// finishing its work.
    fn update_once<F>(
        &mut self,
        read_ticket: ReadTicket<'_>,
        camera: &Camera,
        deadline: time::Deadline,
        render_data_updater: &F,
    ) -> (CsmUpdateInfo, bool)
    where
        F: Fn(dynamic::RenderDataUpdate<'_, M>) + Send + Sync,
    {
        /// Data passed to and from the maybe-parallel update operations.
        struct ChunkUpdateState<M: DynamicMeshTypes, const CHUNK_SIZE: GridCoordinate> {
            chunk_pos: ChunkPos<CHUNK_SIZE>,
            chunk_todo: ChunkTodo,
            chunk_mesh: ChunkMesh<M, CHUNK_SIZE>,

            /// If the update found transparent content, this is set to `Some` to indicate the
            /// volume in which that transparent content is properly depth-sorted.
            has_view_dependence: Option<EyeRegion>,

            mesh_generation_time: TimeStats,
            mesh_callback_time: TimeStats,
            instance_generation_time: TimeStats,
            depth_sort_info: DepthSortInfo,
            depth_sort_time: TimeStats,
        }

        let update_start_time = time::Instant::now();

        let graphics_options = camera.options();
        let view_point = camera.view_position();

        let Some(view_chunk) = point_to_chunk(view_point) else {
            // Outside of the coordinate range we can represent.
            return (
                CsmUpdateInfo {
                    flaws: Flaws::OTHER,
                    prep_time: time::Instant::now().saturating_duration_since(update_start_time),
                    ..CsmUpdateInfo::default()
                },
                false,
            );
        };
        let view_chunk_is_different = self.view_chunk != view_chunk;
        self.view_chunk = view_chunk;

        let todo: &mut CsmTodo<_> = &mut self.todo.lock();

        // Check for mesh options changes that would invalidate the meshes.
        let mesh_options = {
            let current_mesh_options = MeshOptions::new(graphics_options);
            if Some(&current_mesh_options) != self.last_mesh_options.as_ref() {
                todo.all_blocks_and_chunks = true;
                self.last_mesh_options = Some(current_mesh_options);
            }
            self.last_mesh_options.as_ref().none_is_unreachable()
        };

        if !(todo.all_blocks_and_chunks
            || todo.some_chunks_or_blocks
            || view_chunk_is_different
            || !self.eye_region.contains(view_point))
        {
            // There is no work to do, so we can skip all the bookkeeping for an update.
            return (CsmUpdateInfo::default(), false);
        }

        let Ok(ref space) = self.space.read(read_ticket) else {
            // Read ticket isn't adequate.
            return (
                CsmUpdateInfo {
                    flaws: Flaws::INVOCATION,
                    prep_time: time::Instant::now().saturating_duration_since(update_start_time),
                    ..CsmUpdateInfo::default()
                },
                false,
            );
        };

        if mem::take(&mut self.install_listener) {
            space.listen(self.todo.listener());
        }

        // If we need to redo everything, then clear all the old blocks.
        if todo.all_blocks_and_chunks {
            todo.all_blocks_and_chunks = false;
            todo.some_chunks_or_blocks = true;
            todo.blocks.extend(0..=((space.block_data().len() - 1) as BlockIndex));
            self.block_meshes.clear();
            // We don't need to clear self.chunks because they will automatically be considered
            // stale by the new block versioning value.

            self.zero_time = time::Instant::now();
            self.complete_time = None;
        }

        self.chunk_chart.resize_if_needed(camera.view_distance().into_inner());

        let prep_to_update_meshes_time = time::Instant::now();

        let block_updates = self.block_meshes.update(
            &mut todo.blocks,
            space,
            mesh_options,
            if self.startup_chunks_only {
                time::Deadline::Asap
            } else {
                // TODO: don't hardcode this figure here, let the caller specify it
                deadline - Duration::from_micros(500)
            },
            render_data_updater,
        );

        // We are now done with todo preparation, and block mesh updates,
        // and can start updating chunk meshes.

        let block_update_to_chunk_scan_time = time::Instant::now();

        // Drop out-of-range chunks from todo.chunks and self.chunks.
        // We do this before allocating new ones to keep maximum memory usage lower.
        if view_chunk_is_different {
            // TODO: Implement an algorithm to efficiently update when moving to an adjacent chunk.
            // Not urgently needed, though.
            let cache_distance = FreeCoordinate::from(CHUNK_SIZE);
            let retention_distance_squared =
                (camera.view_distance().ceil() + cache_distance).powi(2) as i32;
            self.chunks.retain(|pos, _| {
                pos.min_distance_squared_from(view_chunk) <= retention_distance_squared
            });
            todo.chunks.retain(|pos, _| {
                pos.min_distance_squared_from(view_chunk) <= retention_distance_squared
            });
        }

        // Compute the new value of `self.eye_region`.
        // First, we limit it to the `view_chunk`, because outside that region, we will need to
        // update additional chunks; then as chunks are checked or updated, we constrain it
        // to the `global_depth_sort_validity()` of those chunks.
        let mut new_eye_region: EyeRegion = EyeRegion::from(view_chunk.bounds());

        // This iterator iterates over chunks to be updated, *removing* them from `self.chunks`
        // (so that they can be processed in parallel).
        let space_bounds_in_chunks = space.bounds().divide(CHUNK_SIZE);
        let mut did_not_finish_chunk_scan_due_to_timeout = false;
        let chunk_update_iterator = self
            .chunk_chart
            .chunks(view_chunk, OctantMask::ALL)
            // Create/update in-bounds chunks only.
            .filter(move |chunk_pos| space_bounds_in_chunks.contains_cube(chunk_pos.0))
            .take_while(|_| {
                // Stop processing chunks as soon as we hit the deadline.
                // (This means we'll still overrun the deadline by one chunk's time, but that's
                // the best we can do.)
                let still_have_time = deadline > time::Instant::now();
                if !still_have_time {
                    did_not_finish_chunk_scan_due_to_timeout = true;
                }
                still_have_time
            })
            .filter_map(|chunk_pos| -> Option<ChunkUpdateState<M, CHUNK_SIZE>> {
                // Only process chunks that are in the space bounds
                if !space_bounds_in_chunks.contains_cube(chunk_pos.0) {
                    return None;
                }

                // In order to avoid borrow conflicts resulting from accessing the `self.chunks`
                // and `todo.chunks` maps more than once, we have to *remove* their contents
                // from the maps. This will not cause any trouble visible elsewhere because we
                // have an exclusive borrow of both maps while the entire process proceeds.

                let mut chunk_todo = todo.chunks.remove(&chunk_pos).unwrap_or_else(|| ChunkTodo {
                    state: ChunkTodoState::DirtyMeshAndInstances,
                    needs_depth_sort: None,
                    always_instanced_or_empty: Some(
                        self.block_meshes.always_instanced_or_empty.clone(),
                    ),
                });
                let chunk_mesh_entry = self.chunks.entry(chunk_pos);

                // If the chunk has stale blocks in its mesh, mark it dirty.
                if matches!(
                    chunk_mesh_entry,
                    Entry::Occupied(ref oe) if oe.get().stale_blocks(&self.block_meshes)
                ) {
                    chunk_todo.state = ChunkTodoState::DirtyMeshAndInstances;
                }

                // Check whether the chunk is in a position where it needs depth sorting
                // (and whether it has any transparent geometry).
                //
                // TODO: We could also do frustum culling here, and prioritize sorting
                // chunks that are unsorted and visible.
                let transparent_depends_on_viewpoint_class = if let Entry::Occupied(chunk_mesh_oe) =
                    &chunk_mesh_entry
                    && let chunk_mesh = chunk_mesh_oe.get()
                    && let lbb = chunk_mesh.mesh_local_bounding_box().transparent
                    && let relative_view_point =
                        chunk_mesh.mesh_origin().inverse().transform_point3d(&view_point)
                    && let viewpoint_class =
                        ViewpointClass::from_view_of_aabb(relative_view_point, lbb)
                {
                    if chunk_mesh
                        .meta()
                        .needs_depth_sorting(viewpoint_class, relative_view_point.to_f32())
                    {
                        chunk_todo.needs_depth_sort = Some(viewpoint_class);
                    }

                    Some(viewpoint_class)
                } else {
                    None
                };

                // Decide whether to update the chunk
                let should_update_chunk =
                    chunk_todo.is_not_clean() || matches!(chunk_mesh_entry, Entry::Vacant(_));

                if should_update_chunk {
                    let chunk_mesh = match chunk_mesh_entry {
                        Entry::Occupied(oe) => oe.remove(),
                        Entry::Vacant(_) => ChunkMesh::new(chunk_pos),
                    };

                    Some(ChunkUpdateState {
                        chunk_pos,
                        chunk_todo,
                        chunk_mesh,
                        has_view_dependence: None,
                        mesh_generation_time: TimeStats::default(),
                        mesh_callback_time: TimeStats::default(),
                        instance_generation_time: TimeStats::default(),
                        depth_sort_info: DepthSortInfo::default(),
                        depth_sort_time: TimeStats::default(),
                    })
                } else {
                    // Put chunk_todo back.
                    todo.chunks.insert(chunk_pos, chunk_todo);

                    // This chunk is not being updated, so we can use its existing depth sort
                    // validity.
                    if let Entry::Occupied(chunk_mesh_oe) = &chunk_mesh_entry
                        && let chunk_mesh = chunk_mesh_oe.get()
                        && let Some(viewpoint_class) = transparent_depends_on_viewpoint_class
                        && let Some(additional_constraint) =
                            chunk_mesh.global_depth_sort_validity(viewpoint_class)
                    {
                        new_eye_region = new_eye_region.intersection(&additional_constraint);
                    }

                    None
                }
            });

        // This function updates one chunk (both its mesh and depth sorting).
        let chunk_updater = |mut state: ChunkUpdateState<M, _>| {
            // TODO: The current split between this function and ChunkMesh::recompute() is
            // awkward and leads to misleading TimeStats results. It is motivated by keeping
            // ChunkUpdateState private to the parallel update process, but it's not clear
            // whether that has any value, and got messier when depth sorting moved in here.

            let is_instances_only = state.chunk_todo.state == ChunkTodoState::DirtyInstances;

            // Run mesh and instance calculation, if needed.
            let compute_start = time::Instant::now();
            let actually_changed_mesh = state.chunk_todo.state != ChunkTodoState::Clean
                && state.chunk_mesh.recompute(
                    &mut state.chunk_todo,
                    space,
                    mesh_options,
                    &self.block_meshes,
                );
            let compute_end_depth_sort_start = time::Instant::now();

            let transparent_bounding_box = state.chunk_mesh.mesh_local_bounding_box().transparent;

            if actually_changed_mesh && !transparent_bounding_box.is_empty() {
                // If we rebuilt the mesh then we need a new depth sort,
                // whether or not we planned on one.
                state.chunk_todo.needs_depth_sort = Some(ViewpointClass::from_view_of_aabb(
                    state.chunk_mesh.mesh_origin().inverse().transform_point3d(&view_point),
                    transparent_bounding_box,
                ));
            }

            // Run depth sort, if needed.
            let mut actually_sorted_indices = None;
            let mut ran_depth_sort = false;
            if let Some(viewpoint_class) = state.chunk_todo.needs_depth_sort.take() {
                ran_depth_sort = true;
                let DepthSortResult { changed, info } =
                    state.chunk_mesh.depth_sort_for_view(viewpoint_class, view_point);
                actually_sorted_indices = changed;
                state.depth_sort_info += info;

                state.has_view_dependence =
                    state.chunk_mesh.global_depth_sort_validity(viewpoint_class);
            } else {
                if !transparent_bounding_box.is_empty() {
                    let viewpoint_class = ViewpointClass::from_view_of_aabb(
                        state.chunk_mesh.mesh_origin().inverse().transform_point3d(&view_point),
                        transparent_bounding_box,
                    );
                    state.has_view_dependence =
                        state.chunk_mesh.global_depth_sort_validity(viewpoint_class);
                }
            }

            let depth_sort_end_update_start = time::Instant::now();

            // Update render data, if we made any changes requiring it.
            let run_updater = actually_changed_mesh || actually_sorted_indices.is_some();
            if run_updater {
                render_data_updater(
                    state
                        .chunk_mesh
                        .borrow_for_update(if actually_changed_mesh {
                            None
                        } else {
                            actually_sorted_indices
                        })
                        .none_is_unreachable(),
                );
            }
            let update_end = time::Instant::now();

            // If we now know that no dynamic depth sorting is required, drop the mesh.
            if !state.chunk_mesh.meta().needs_depth_sorting_somewhere() {
                state.chunk_mesh.drop_mesh_but_keep_metadata();
            }

            let compute_time =
                compute_end_depth_sort_start.saturating_duration_since(compute_start);
            let updater_time = update_end.saturating_duration_since(depth_sort_end_update_start);
            if actually_changed_mesh {
                state.mesh_generation_time += TimeStats::one(compute_time);
            } else if is_instances_only {
                state.instance_generation_time += TimeStats::one(compute_time);
            }
            if run_updater {
                state.mesh_callback_time += TimeStats::one(updater_time);
            }
            if ran_depth_sort {
                state.depth_sort_time += TimeStats::one(
                    depth_sort_end_update_start
                        .saturating_duration_since(compute_end_depth_sort_start),
                );
            }

            #[cfg(feature = "rerun")]
            if self.rerun_destination.is_enabled() {
                self.rerun_destination.log(
                    &"one_chunk_compute_ms".into(),
                    &rg::milliseconds(compute_time),
                );
                self.rerun_destination.log(
                    &"one_chunk_update_ms".into(),
                    &rg::milliseconds(updater_time),
                );
            }

            state
        };

        let to_put_back = cfg_select! {
            feature = "auto-threads" => ParallelBridge::par_bridge(chunk_update_iterator),
            _ => chunk_update_iterator
        }
        .map(chunk_updater)
        .collect::<Vec<_>>();

        // Put updated chunks back in the maps
        let mut chunk_mesh_generation_times = TimeStats::default();
        let mut chunk_instance_generation_times = TimeStats::default();
        let mut chunk_mesh_callback_times = TimeStats::default();
        let mut chunk_depth_sort_info = DepthSortInfo::default();
        let mut chunk_depth_sort_times = TimeStats::default();
        for ChunkUpdateState {
            chunk_pos,
            chunk_todo,
            chunk_mesh,
            has_view_dependence,
            mesh_generation_time,
            mesh_callback_time,
            instance_generation_time,
            depth_sort_info,
            depth_sort_time,
        } in to_put_back
        {
            if let Some(bb) = has_view_dependence {
                new_eye_region = new_eye_region.intersection(&bb)
            }

            self.chunks.insert(chunk_pos, chunk_mesh);
            todo.chunks.insert(chunk_pos, chunk_todo);

            chunk_mesh_generation_times += mesh_generation_time;
            chunk_mesh_callback_times += mesh_callback_time;
            chunk_instance_generation_times += instance_generation_time;
            chunk_depth_sort_info += depth_sort_info;
            chunk_depth_sort_times += depth_sort_time;
        }

        self.eye_region = new_eye_region;

        // Record outcome of processing.
        if !did_not_finish_chunk_scan_due_to_timeout && block_updates.all_done() {
            // If the chunk scan is finished, then all chunks must be updated.
            // If, also, there are no block mesh updates in flight, then we know that
            // there is no unfinished work left to do.
            todo.some_chunks_or_blocks = false;
        }
        if !did_not_finish_chunk_scan_due_to_timeout {
            // If we completed the startup chunk-only updates, then we can move on to full updates.
            self.startup_chunks_only = false;
        }
        // This differs from the above condition in that it might be true even if the scan
        // timed out. TODO: If we short-circuit earlier, we can avoid needing to distinguish
        // that case.
        let complete = block_updates.all_done() && !todo.some_chunks_or_blocks;

        // Instant at which we finished all processing
        let end_all_time = time::Instant::now();

        if complete && self.complete_time.is_none() {
            log::debug!(
                "SpaceRenderer({space}): all meshes done in {time}",
                space = self.space().name(),
                time = end_all_time.saturating_duration_since(self.zero_time).refmt(&ConciseDebug)
            );
            #[cfg(feature = "rerun")]
            if self.rerun_destination.is_enabled() {
                self.rerun_destination.log(
                    &"all_meshes_done".into(),
                    &rg::archetypes::Scalars::new([-10.0]),
                );
            }
            self.complete_time = Some(end_all_time);
        }

        let mut flaws = Flaws::empty();
        if !complete {
            // log::debug!(
            //     "marking out of time, deadline was {:?}, actual time {:?}, did_not_finish={did_not_finish_chunk_scan_due_to_timeout} bud={}",
            //     deadline.remaining_since(update_start_time),
            //     end_all_time.saturating_duration_since(update_start_time),
            //     block_updates.all_done()
            // );
            flaws |= Flaws::OUT_OF_TIME;
        }

        (
            CsmUpdateInfo {
                flaws,
                total_time: end_all_time.saturating_duration_since(update_start_time),
                prep_time: prep_to_update_meshes_time.saturating_duration_since(update_start_time),
                chunk_scan_time: end_all_time
                    .saturating_duration_since(block_update_to_chunk_scan_time)
                    .saturating_sub(
                        chunk_mesh_generation_times.sum + chunk_mesh_callback_times.sum,
                    ),
                chunk_mesh_generation_times,
                chunk_instance_generation_times,
                chunk_mesh_callback_times,
                depth_sort_info: chunk_depth_sort_info,
                depth_sort_times: chunk_depth_sort_times,
                block_updates,
            },
            deadline < end_all_time,
        )
    }

    /// Returns information about the resource consumption and current state of a
    /// [`ChunkedSpaceMesh`].
    ///
    /// This information is intended to be displayed adjacent to the [`CsmUpdateInfo`] obtained
    /// from calling [`Self::update()`].
    pub fn state_info(&self) -> StateInfo {
        StateInfo {
            eye_region: self.eye_region,

            // TODO: cache this info to avoid needing to traverse all blocks/chunks repeatedly.
            block_count: self.block_meshes.meshes.len(),
            block_total_cpu_byte_size: self
                .block_meshes
                .meshes
                .iter()
                .map(|vbm| vbm.data.heap_bytes_owned())
                .sum(),
            chunk_count: self.chunks.len(),
            chunk_total_cpu_byte_size: self.chunks.values().map(ChunkMesh::mesh_byte_size).sum(),
        }
    }

    /// Returns a handle to the job queue, which may be used by background tasks (which you supply)
    /// to make progress in generating meshes separately from the [`Self::update()`] operation.
    pub fn job_queue(&self) -> &dynamic::MeshJobQueue<M> {
        self.block_meshes.job_queue()
    }

    /// Returns the chunk in which the camera from the most recent [`Self::update()`] was located.
    /// This may be used as the origin point to iterate over chunks in view.
    pub fn view_chunk(&self) -> ChunkPos<CHUNK_SIZE> {
        self.view_chunk
    }

    /// Produces lines that visualize the bounding boxes of the contents of visible nonempty chunks.
    /// Currently, these consist of three separate bounding boxes per chunk:
    ///
    /// * Opaque geometry
    /// * Transparent geometry
    /// * Instanced blocks
    #[doc(hidden)] // TODO: good public API?
    pub fn chunk_debug_lines(&self, camera: &Camera, output: &mut impl Extend<[lines::Vertex; 2]>) {
        for chunk_mesh in self.iter_in_view(camera) {
            chunk_mesh.chunk.chunk_debug_lines(camera, output);
        }

        self.eye_region.wireframe_points(&mut lines::colorize(
            output,
            rgba_const!(1.0, 0.0, 0.0, 1.0),
        ));
    }

    /// Activate logging performance information as time series to a Rerun stream.
    #[cfg(feature = "rerun")]
    pub fn log_time_series_to_rerun(&mut self, destination: rg::Destination) {
        self.rerun_destination = destination;

        // Set up time series styling
        self.rerun_destination.log_static(
            &"one_chunk_compute_ms".into(),
            &rg::archetypes::SeriesPoints::new(),
        );
        self.rerun_destination.log_static(
            &"one_chunk_update_ms".into(),
            &rg::archetypes::SeriesPoints::new(),
        );
        self.rerun_destination.log_static(
            &"all_meshes_done".into(),
            &rg::archetypes::SeriesPoints::new().with_names(["all meshes done"]),
        );
    }
}

// -------------------------------------------------------------------------------------------------

/// Performance info from a [`ChunkedSpaceMesh`]'s per-frame update.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
#[non_exhaustive]
pub struct CsmUpdateInfo {
    /// Flaws detected during update.
    /// Note that this does not include mesh flaws; the caller must gather those when
    /// drawing the chunks.
    pub flaws: Flaws,
    /// Total time spent on the update.
    pub total_time: Duration,
    /// Time spent on gathering information before starting the chunk scan.
    pub prep_time: Duration,
    /// Time spent on traversing chunks in view this frame,
    /// excluding the actual chunk mesh generation operations.
    pub chunk_scan_time: Duration,
    /// Time spent on building chunk meshes & block instances this frame.
    pub chunk_mesh_generation_times: TimeStats,
    /// Time spent on only block instances within chunks this frame.
    pub chunk_instance_generation_times: TimeStats,
    /// Time spent on `chunk_mesh_updater` callbacks this frame.
    pub chunk_mesh_callback_times: TimeStats,
    #[doc(hidden)]
    pub depth_sort_info: DepthSortInfo,
    /// Time spent on dynamic depth sorting.
    #[doc(hidden)]
    pub depth_sort_times: TimeStats,
    /// Time spent on building block meshes this frame.
    block_updates: dynamic::blocks::VbmUpdateInfo,
}

/// Info about the resource consumption and current state of a [`ChunkedSpaceMesh`].
///
/// This information is intended to be displayed adjacent to the [`CsmUpdateInfo`] obtained
/// from calling [`ChunkedSpaceMesh::update()`].
#[derive(Clone, Debug, Default, Eq, PartialEq)]
#[non_exhaustive]
pub struct StateInfo {
    /// Bounding box of view positions in which [`ChunkedSpaceMesh::update()`] does not
    /// need to repeat any view-dependent work and need not be called again.
    eye_region: EyeRegion,

    /// Number of block meshes that currently exist.
    pub block_count: usize,
    /// Total in-memory size of block mesh data.
    pub block_total_cpu_byte_size: usize,

    /// Number of chunks that currently exist.
    pub chunk_count: usize,
    /// Total in-memory size of chunk data (not counting [`ChunkMesh::render_data`]).
    pub chunk_total_cpu_byte_size: usize,
}

impl Fmt<StatusText> for CsmUpdateInfo {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>, fopt: &StatusText) -> fmt::Result {
        let CsmUpdateInfo {
            flaws,
            total_time: _,
            prep_time,
            chunk_scan_time,
            chunk_mesh_generation_times,
            chunk_instance_generation_times,
            chunk_mesh_callback_times,
            depth_sort_info:
                DepthSortInfo {
                    elements_sorted,
                    groups_sorted,
                    static_groups_sorted,
                },
            depth_sort_times,
            block_updates,
        } = self;
        write!(
            fmt,
            indoc! {"
                Space prep     {prep_time}       Mesh flaws: {flaws}
                {block_updates}
                Chunk scan     {chunk_scan_time}
                      mesh gen {chunk_mesh_generation_times}
                      inst gen {chunk_instance_generation_times}
                      Z sort   {depth_sort_times} ({elements_sorted:6} elems grouped in {groups_sorted:3} dyn + {static_groups_sorted:3} static)
                      upload   {chunk_mesh_callback_times}\
            "},
            flaws = flaws,
            prep_time = prep_time.refmt(fopt),
            block_updates = block_updates.refmt(fopt),
            chunk_scan_time = chunk_scan_time.refmt(fopt),
            chunk_mesh_generation_times = chunk_mesh_generation_times,
            chunk_instance_generation_times = chunk_instance_generation_times,
            chunk_mesh_callback_times = chunk_mesh_callback_times,
            elements_sorted = elements_sorted,
            groups_sorted = groups_sorted,
            static_groups_sorted = static_groups_sorted,
            depth_sort_times = depth_sort_times,
        )
    }
}

impl Fmt<StatusText> for StateInfo {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>, fopt: &StatusText) -> fmt::Result {
        let StateInfo {
            eye_region,
            block_count,
            block_total_cpu_byte_size,
            chunk_count,
            chunk_total_cpu_byte_size,
        } = self;
        write!(
            fmt,
            indoc! {"
                Eye region: {eye_region}
                Mem: {block_mib} MiB for {block_count} blocks, {chunk_mib} MiB for {chunk_count} chunks\
            "},
            eye_region = eye_region.refmt(fopt),
            chunk_mib = chunk_total_cpu_byte_size / (1024 * 1024),
            chunk_count = chunk_count,
            block_mib = block_total_cpu_byte_size / (1024 * 1024),
            block_count = block_count,
        )
    }
}

impl CsmUpdateInfo {
    /// Combine two updates for the *same* [`ChunkedSpaceMesh`],
    /// where `self` is the first and `other` is the second.
    ///
    /// Times are summed, but flaws are replaced since any flaws in the first update are obsolete.
    fn add_second_pass(&mut self, other: Self) {
        let Self {
            flaws,
            total_time,
            prep_time,
            chunk_scan_time,
            chunk_mesh_generation_times,
            chunk_instance_generation_times,
            chunk_mesh_callback_times,
            depth_sort_info,
            depth_sort_times,
            block_updates,
        } = self;
        *flaws = other.flaws; // replace!
        *total_time += other.total_time;
        *prep_time += other.prep_time;
        *chunk_scan_time += other.chunk_scan_time;
        *chunk_mesh_generation_times += other.chunk_mesh_generation_times;
        *chunk_instance_generation_times += other.chunk_instance_generation_times;
        *chunk_mesh_callback_times += other.chunk_mesh_callback_times;
        *depth_sort_info += other.depth_sort_info;
        *depth_sort_times += other.depth_sort_times;
        *block_updates += other.block_updates;
    }
}

// -------------------------------------------------------------------------------------------------

/// [`ChunkedSpaceMesh`]'s set of things that need recomputing.
#[derive(Debug, Default)]
struct CsmTodo<const CHUNK_SIZE: GridCoordinate> {
    /// Set when we need to rebuild all meshes.
    /// This is set when, for example, graphics options change.
    all_blocks_and_chunks: bool,

    /// Set whenever we mark something in `self.blocks` or `self.chunks`
    /// (but not `self.all_blocks_and_chunks`);
    /// cleared whenever we finish updating everything.
    some_chunks_or_blocks: bool,

    // TODO: Benchmark using a BitSet instead.
    blocks: hashbrown::HashSet<BlockIndex>,

    /// Membership in this table indicates that the corresponding [`ChunkMesh`] *exists;*
    /// todos for chunks outside of the view area are not tracked.
    chunks: hashbrown::HashMap<ChunkPos<CHUNK_SIZE>, ChunkTodo>,
}

impl<const CHUNK_SIZE: GridCoordinate> CsmTodo<CHUNK_SIZE> {
    fn initially_dirty() -> Self {
        Self {
            all_blocks_and_chunks: true,
            some_chunks_or_blocks: false,
            blocks: Default::default(),
            chunks: Default::default(),
        }
    }

    fn modify_block_and_adjacent<F>(&mut self, cube: Cube, mut f: F)
    where
        F: FnMut(&mut ChunkTodo),
    {
        // Mark adjacent blocks to account for opaque faces hiding adjacent
        // blocks' faces. We don't need to bother with the current block since
        // the adjacent chunks will always include it (presuming that the chunk
        // size is greater than 1).
        for direction in Face::ALL {
            let (chunk_pos, _) = cube_to_chunk(cube + direction.normal_vector());
            if let Some(chunk) = self.chunks.get_mut(&chunk_pos) {
                f(chunk);
            }
        }
    }
}

impl<const CHUNK_SIZE: GridCoordinate> listen::Store<SpaceChange> for CsmTodo<CHUNK_SIZE> {
    fn receive(&mut self, messages: &[SpaceChange]) {
        for message in messages {
            match *message {
                SpaceChange::EveryBlock => {
                    self.all_blocks_and_chunks = true;
                    self.blocks.clear();
                    self.chunks.clear();
                }
                SpaceChange::CubeBlock {
                    cube,
                    old_block_index,
                    new_block_index,
                    ..
                } => {
                    self.some_chunks_or_blocks = true;
                    self.modify_block_and_adjacent(cube, |chunk_todo| {
                        // TODO(instancing): Once we have "temporarily instance anything",
                        // the right thing to do here is only check the old index, not the new one,
                        // because what we're actually checking is whether the old block *in our
                        // mesh* is instanced or not, which this is merely an approximation of.
                        if chunk_todo.has_always_instanced(old_block_index)
                            && chunk_todo.has_always_instanced(new_block_index)
                        {
                            chunk_todo.state |= ChunkTodoState::DirtyInstances;
                        } else {
                            chunk_todo.state |= ChunkTodoState::DirtyMeshAndInstances;
                        }
                    });
                }
                SpaceChange::CubeLight { .. } => {
                    // Meshes are not affected by light
                }
                SpaceChange::BlockIndex(index) | SpaceChange::BlockEvaluation(index) => {
                    if !self.all_blocks_and_chunks {
                        self.some_chunks_or_blocks = true;
                        self.blocks.insert(index);
                    }
                }
                SpaceChange::Physics => {}
            }
        }
    }
}

/// Output of [`ChunkedSpaceMesh::iter_in_view()`].
#[derive(Debug)]
#[non_exhaustive]
pub struct InViewChunkRef<'a, M: DynamicMeshTypes, const CHUNK_SIZE: GridCoordinate> {
    /// The chunk mesh.
    pub chunk: &'a ChunkMesh<M, CHUNK_SIZE>,
    /// Whether the chunk’s main mesh (non-instanced blocks) is in view of the camera.
    pub mesh_in_view: bool,
    /// Whether any of the chunk’s [`ChunkMesh::block_instances()`] are in view of the camera.
    pub instances_in_view: bool,
}

// -------------------------------------------------------------------------------------------------

// SAFETY: Infinity is not NaN, so it is permitted.
const NN_INF: NotNan<FreeCoordinate> = unsafe { NotNan::new_unchecked(f64::INFINITY) };
// SAFETY: Infinity is not NaN, so it is permitted.
const NN_NEG_INF: NotNan<FreeCoordinate> = unsafe { NotNan::new_unchecked(f64::NEG_INFINITY) };

/// The set of viewpoints for which a [`ChunkedSpaceMesh`] is ready for rendering
/// and does not need to be [updated][ChunkedSpaceMesh::update] again.
//---
// Design note: The coordinates are `FreeCoordinate`/`f64` in order to have enough precision
// for long-distance accuracy, since this is a world-space position rather than a mesh-relative
// one. If we ever switch to using fixed-point coordinates for world space, this is one of the
// places that should change.
#[derive(Clone, Copy, Eq, Hash, PartialEq)]
pub(in crate::dynamic) struct EyeRegion(pub(in crate::dynamic) Box3D<NotNan<FreeCoordinate>, Cube>);

impl EyeRegion {
    pub const EMPTY: Self = Self(Box3D::new(
        point3(NN_INF, NN_INF, NN_INF),
        point3(NN_NEG_INF, NN_NEG_INF, NN_NEG_INF),
    ));

    pub(crate) fn from_mesh_local(
        mesh_origin: Translation3D<FreeCoordinate, MeshRel, Cube>,
        local_depth_sort_validity: Aabb,
    ) -> EyeRegion {
        // In principle, this should make sure that the translation arithmetic always rounds
        // inward. In practice, it is probably unnecessary.
        EyeRegion(
            mesh_origin
                .transform_box3d(&Box3D::<f64, MeshRel>::from(local_depth_sort_validity))
                .try_cast()
                .none_is_unreachable(),
        )
    }

    pub fn intersection(&self, other: &Self) -> Self {
        match self.0.intersection(&other.0) {
            Some(b) => EyeRegion(b),
            None => EyeRegion::EMPTY,
        }
    }

    pub fn contains(&self, point: FreePoint) -> bool {
        self.0.to_f64().contains_inclusive(point)
    }

    fn fmt_common(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self(Box3D {
            min:
                Point3D {
                    x: lx,
                    y: ly,
                    z: lz,
                    ..
                },
            max:
                Point3D {
                    x: hx,
                    y: hy,
                    z: hz,
                    ..
                },
        }) = self;
        write!(
            f,
            "({lx:+6.1}..{hx:+6.1}, {ly:+6.1}..{hy:+6.1}, {lz:+6.1}..{hz:+6.1})"
        )
    }
}

impl Default for EyeRegion {
    fn default() -> Self {
        Self::EMPTY
    }
}

impl From<GridAab> for EyeRegion {
    fn from(value: GridAab) -> Self {
        // lossless conversion from i32 to f64
        Self(Box3D::from(value).cast::<NotNan<f64>>())
    }
}

impl lines::Wireframe for EyeRegion {
    fn wireframe_points<E: Extend<[lines::Vertex; 2]>>(&self, output: &mut E) {
        let b = self.0.to_f64();
        if let Some(aab) = Aab::checked_from_lower_upper(b.min, b.max) {
            aab.wireframe_points(output)
        }
        // else the box is empty
    }
}

impl fmt::Debug for EyeRegion {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_common(f)
    }
}

impl Fmt<StatusText> for EyeRegion {
    fn fmt(&self, f: &mut fmt::Formatter<'_>, _: &StatusText) -> fmt::Result {
        self.fmt_common(f)
    }
}
