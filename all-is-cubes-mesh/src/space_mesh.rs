use alloc::boxed::Box;
use alloc::vec::Vec;
use core::fmt;
use core::mem;
use core::ops;
use core::range::Range;

use descriptive_unwrap::ResultExt as _;
use exhaust::Exhaust;
use itertools::izip;
use smallvec::SmallVec;

use all_is_cubes::math::{Cube, Face, FaceMap, GridAab, Vol};
use all_is_cubes::space::{self, BlockIndex, Space};
use all_is_cubes_render::Flaws;

use crate::heap::{self, HeapUsage};
use crate::texture::Channels;
use crate::{
    Aabb, Aabbs, BlockMesh, IndexBound, IndexSlice, IndexVec, IndexVecDeque, Ixtend as _,
    IxtendFront as _, MeshOptions, MeshRel, MeshTypes, OutOfMemory, Position, TooComplex, Vertex,
    ViewpointClass, depth_sorting, index_range_len, index_range_to_usize, reserve_vertices,
};

#[cfg(doc)]
use crate::texture;

// -------------------------------------------------------------------------------------------------

type BlockIndexSet = crate::BitSet<BlockIndex>;

/// A triangle mesh representation of a [`Space`] (or part of it).
///
/// [`SpaceMesh`]es are assembled from [`BlockMesh`]es.
///
/// A [`SpaceMesh`] may be reused as a [`Space`] is modified by calling [`SpaceMesh::compute()`].
/// Currently, the only benefit of this is avoiding reallocating memory;
/// there is not yet any support for patching existing meshes to reflect small changes.
///
/// The type parameter `M` allows generating meshes suitable for the target graphics API by
/// providing a suitable implementation of [`MeshTypes`].
pub struct SpaceMesh<M: MeshTypes> {
    vertices: (Vec<M::Vertex>, Vec<<M::Vertex as Vertex>::SecondaryData>),
    indices: IndexVec,

    meta: MeshMeta<M>,
}

impl<M: MeshTypes> SpaceMesh<M> {
    /// Computes a triangle mesh of a [`Space`].
    ///
    /// Shorthand for
    /// <code>[SpaceMesh::default()].[compute][SpaceMesh::compute](space, bounds, options, block_meshes)</code>.
    #[inline]
    pub fn new<'p, P>(
        space: &space::Read<'_>,
        bounds: GridAab,
        options: &MeshOptions<M>,
        block_meshes: P,
    ) -> Self
    where
        P: GetBlockMesh<'p, M>,
    {
        let mut this = Self::default();
        this.compute(space, bounds, options, block_meshes);
        this
    }

    /// The data of the vertices of the mesh, in an arbitrary order in two “columns”.
    /// It is up to the [`Vertex`] type to decide what data appears in each column.
    ///
    /// Use [`indices()`](`Self::indices`) and the [`MeshMeta`] range methods to determine how to
    /// use them.
    #[inline]
    pub fn vertices(&self) -> (&[M::Vertex], &[<M::Vertex as Vertex>::SecondaryData]) {
        (&self.vertices.0, &self.vertices.1)
    }

    /// The indices of the mesh. Each consecutive three numbers denote a triangle
    /// whose vertices are in the specified positions in [`vertices()`](Self::vertices).
    /// Note that all triangles containing any partial transparency are repeated
    /// several times to enable selection of a desired draw ordering; in order to
    /// draw only one desired set, use [`MeshMeta::opaque_range()`] and
    /// [`MeshMeta::transparent_range()`] to choose subslices of this.
    #[inline]
    pub fn indices(&self) -> IndexSlice<'_> {
        self.indices.as_slice(..)
    }

    /// The metadata of the mesh, which describes how to use the indices for drawing,
    /// but does not own them or the vertices.
    #[inline]
    pub fn meta(&self) -> &MeshMeta<M> {
        &self.meta
    }

    /// Discard the data (vertices and indices) and return the metadata.
    /// This is appropriate for use when the data has been copied to a GPU or data file
    /// and is no longer needed in CPU memory.
    #[inline]
    pub fn into_meta(self) -> MeshMeta<M> {
        self.meta
    }

    /// True if there is nothing to draw.
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.indices().is_empty()
    }

    #[allow(dead_code, reason = "used conditionally")]
    fn consistency_check(&self) {
        assert_eq!(self.vertices.0.len(), self.vertices.1.len());
        assert_eq!(self.opaque_range().start, 0);

        // Check the transparent ranges are internally consistent, but only if the mesh is complete.
        if !crate::mesh_might_be_incomplete(self.flaws()) {
            let len_transparent_unculled =
                ops::Range::from(self.transparent_range(ViewpointClass::WITHIN)).len();
            for viewpoint_class in ViewpointClass::exhaust() {
                let len = ops::Range::from(self.transparent_range(viewpoint_class)).len();
                assert!(
                    len <= len_transparent_unculled,
                    "transparent range {viewpoint_class:?} is longer \
                    ({len}) than the unculled length {len_transparent_unculled}"
                );
            }
        }

        assert!(self.opaque_range().end.is_multiple_of(3));
        assert!(self.indices().len().is_multiple_of(3));
        for index in self.indices().iter_u32() {
            assert!(index < self.vertices.0.len() as u32);
        }

        let computed_bounding_box: Aabbs = self.compute_bounding_box_from_scratch();
        let stored_bounding_box = self.bounding_box();
        if crate::mesh_might_be_incomplete(self.flaws()) {
            // If mesh building was interrupted, the stored box might be too big
            // without this indicating an error.
            assert!(
                stored_bounding_box.union(computed_bounding_box) == stored_bounding_box,
                "bounding box of vertices {computed_bounding_box:?} \
                    not contained by recorded bounding box {stored_bounding_box:?}"
            );
        } else {
            assert_eq!(
                computed_bounding_box, stored_bounding_box,
                "computed bounding box ≠ recorded bounding box"
            );
        }

        for viewpoint_class in ViewpointClass::exhaust() {
            self.ngm.transparent[viewpoint_class.to_index()]
                .consistency_check(viewpoint_class, self.bounding_box().transparent);
        }
    }

    /// Returns the total memory occupied by this [`SpaceMesh`] value and all its owned objects,
    /// not counting the textures it references or memory allocator overhead.
    pub fn total_byte_size(&self) -> usize {
        size_of::<Self>() + self.heap_bytes_owned()
    }

    /// Computes triangles for the contents of `space` within `bounds` and stores them
    /// in `self`.
    ///
    /// The generated vertex positions will be translated so that `bounds.lower_bounds()`
    /// in `space`'s coordinate system will be zero in the mesh's coordinate system ([`MeshRel`]).
    /// (This ensures that large `Space`s do not affect the precision of rendering.)
    ///
    /// `block_meshes` should be the result of [`block_meshes_for_space`] or another
    /// implementor of [`GetBlockMesh`],
    /// and must be up-to-date with the [`Space`]'s blocks or the result will be inaccurate
    /// and may contain severe lighting errors.
    ///
    /// Note about edge case behavior: This algorithm does not use the [`Space`]'s block data
    /// at all. Thus, it always has a consistent interpretation based on
    /// `block_meshes` (as opposed to, for example, using face opacity data not the
    /// same as the meshes and thus producing a rendering with gaps in it).
    ///
    /// [`block_meshes_for_space`]: super::block_meshes_for_space
    pub fn compute<'p, P>(
        &mut self,
        space: &space::Read<'_>,
        bounds: GridAab,
        options: &MeshOptions<M>,
        block_meshes: P,
    ) where
        P: GetBlockMesh<'p, M>,
    {
        match self.compute_inner(
            |cube| space.get_block_index(cube),
            bounds,
            options,
            block_meshes,
        ) {
            Ok(()) => (),
            Err(error) => {
                self.meta.ngm.flaws |= error.to_flaws();
                // Recompute the bounding box because it might be wrong.
                self.meta.ngm.bounding_box = self.compute_bounding_box_from_scratch();
            }
        }

        #[cfg(debug_assertions)]
        self.consistency_check();
    }

    /// Compute from `Space` data already captured.
    ///
    /// `snapshot` must be 1 cube bigger than the desired mesh size, to allow neighbor checks.
    //---
    // TODO: To be used for background meshing <https://github.com/kpreid/all-is-cubes/issues/472>
    #[allow(dead_code)]
    pub(crate) fn compute_from_snapshot<'p, P>(
        &mut self,
        snapshot: &Snapshot,
        options: &MeshOptions<M>,
        block_meshes: P,
    ) where
        P: GetBlockMesh<'p, M>,
    {
        match self.compute_inner(
            |cube| snapshot.get(cube),
            snapshot.bounds,
            options,
            block_meshes,
        ) {
            Ok(()) => (),
            Err(error) => {
                self.meta.ngm.flaws |= error.to_flaws();
            }
        }
    }

    fn compute_inner<'p, P>(
        &mut self,
        space_data_source: impl Fn(Cube) -> Option<BlockIndex>,
        bounds: GridAab,
        options: &MeshOptions<M>,
        mut block_meshes: P,
    ) -> Result<(), TooComplex>
    where
        P: GetBlockMesh<'p, M>,
    {
        // Clear storage so allocations are reused but nothing else is
        {
            let Self {
                vertices: (v0, v1),
                indices,
                meta,
            } = self;
            v0.clear();
            v1.clear();
            indices.clear();
            meta.clear();
        }

        // Use the existing index allocation as an (empty) deque for bidirectional insertions.
        let mut opaque_indices_deque = IndexVecDeque::from(mem::take(&mut self.indices));

        // Use temporary buffer for preparing the transparent indices (split by direction)
        // which are going to be sorted and duplicated.
        // TODO: Consider reuse
        let mut transparent_indices: FaceMap<IndexVec> = FaceMap::default();

        let mut index_count: IndexBound = 0;

        let write_result = bounds.interior_iter().try_for_each(|cube| -> Result<(), TooComplex> {
            // TODO: On out-of-range, draw an obviously invalid block instead of an invisible one?
            // Do we want to make it the caller's responsibility to specify in-bounds?
            let index: BlockIndex = match space_data_source(cube) {
                Some(index) => index,
                None => return Ok(()), // continue in try_for_each() loop
            };
            let Some(block_mesh) = block_meshes.get_block_mesh(index, cube, true) else {
                // Skip this cube exactly as if it wasn't in bounds
                return Ok(());
            };

            let already_seen_index = !self.meta.ngm.block_indices_used.insert(index)?;

            if !already_seen_index {
                // Capture texture handles to ensure that our texture coordinates stay valid.
                self.meta.textures_used.try_reserve(block_mesh.textures().len())?;
                self.meta.textures_used.extend(block_mesh.textures().iter().cloned());
                // Record flaws
                self.meta.ngm.flaws |= block_mesh.flaws();
            }

            // translate vertices so lower_bounds of the space is the origin of the mesh.
            let translation = cube - bounds.lower_bounds().to_vector();

            write_block_mesh_to_space_mesh(
                block_mesh,
                translation,
                &mut self.vertices,
                &mut opaque_indices_deque,
                &mut transparent_indices,
                &mut self.meta,
                &mut index_count,
                options.limit_indices_per_mesh,
                |face, meta| {
                    let adjacent_cube = cube + face.normal_vector();
                    if let Some(adj_block_index) = space_data_source(adjacent_cube)
                        && block_meshes
                            .get_block_mesh(adj_block_index, adjacent_cube, false)
                            .is_some_and(|bm| bm.face_vertices[face.opposite()].fully_opaque)
                    {
                        // Don't draw obscured faces, but do record that we depended on them.
                        meta.ngm.block_indices_used.insert(adj_block_index)?;
                        return Ok(true);
                    }
                    Ok(false)
                },
            )?;

            Ok(())
        });

        match write_result {
            Ok(()) | Err(TooComplex::TooManyIndices | TooComplex::TooManyVertices) => {
                // Finish indices whether or not they will be incomplete.
                self.store_indices_and_finish_compute(
                    opaque_indices_deque,
                    transparent_indices,
                    options.limit_indices_per_mesh,
                )?;
            }
            Err(TooComplex::OutOfMemory) => {
                // Stop because we should not try to allocate more memory.
            }
        }

        write_result
    }

    /// Store freshly computed indices into this mesh.
    ///
    /// This function is used at the end of [`Self::compute_inner()`] and `From<BlockMesh>`
    /// to complete the common portions of their work, after the vertices have been written.
    ///
    /// ## Depth ordering of transparency
    ///
    /// Given the indices of vertices of transparent geometry, this function copies them
    /// in various combinations into `self.indices`, and records the array-index ranges which
    /// contain each of these copies in `self.opaque_range` and `self.transparent_ranges`.
    /// Each of these copies corresponds to a separate [`ViewpointClass`] value, so that it may
    /// be depth sorted later, and is filtered (culled) so that it does not contain any triangles
    /// which are guaranteed to be never visible from the possible viewing directions corresponding
    /// to that [`ViewpointClass`].
    ///
    /// The indices of the opaque triangles must have already been written into `self.indices`.
    fn store_indices_and_finish_compute(
        &mut self,
        opaque_indices_deque: IndexVecDeque,
        transparent_indices: FaceMap<IndexVec>,
        limit_indices: IndexBound,
    ) -> Result<(), TooComplex> {
        self.indices = IndexVec::from(opaque_indices_deque);

        // Set the opaque range to all indices which have already been stored
        // (which will be the opaque ones only).
        self.meta.ngm.opaque_range =
            Range::from(0..IndexBound::try_from(self.indices.len()).err_is_unreachable());

        depth_sorting::store_transparent_indices::<M>(
            &mut self.indices,
            &mut self.meta.ngm.transparent,
            transparent_indices,
            limit_indices,
        )?;

        Ok(())
    }

    /// Compute the bounding box this mesh *should* have from the vertices
    /// (that are used by the indices).
    ///
    /// This function is used only for testing and for repairing meshes whose computation was
    /// interrupted by an error.
    ///
    /// # Panics
    ///
    /// Panics if the mesh contains indices with no corresponding vertices (out of range).
    fn compute_bounding_box_from_scratch(&self) -> Aabbs {
        let get_position = |index: u32| self.vertices.0[index as usize].position();
        Aabbs {
            opaque: Aabb::from_iter(
                self.indices.as_slice(self.opaque_range()).iter_u32().map(get_position),
            ),
            // Note: This will iterate over redundant indices from the many viewpoint classes,
            // but that is necessary because, if we’re doing this recomputation, `self.indices`
            // may be incomplete such that picking any one class would miss some vertices.
            transparent: Aabb::from_iter(ViewpointClass::exhaust().flat_map(|class| {
                self.indices
                    .as_slice(self.transparent_range(class))
                    .iter_u32()
                    .map(get_position)
            })),
        }
    }

    /// Sort the existing indices of
    /// [`self.transparent_range(viewpoint_class)`][MeshMeta::transparent_range]
    /// as appropriate for the given `view_position`, so that transparent surfaces will be properly
    /// rendered back-to-front.
    ///
    /// `view_position` must be in the same coordinate system as `self`’s vertices ([`MeshRel`]).
    /// The resulting ordering is unspecified if `view_position` is not a position for which
    /// [`ViewpointClass::from_view_of_aabb()`] would return `viewpoint_class`.
    ///
    /// The amount of sorting performed, if any, depends on the specific value of `viewpoint_class`.
    /// Some classes merely require a single sort that is performed lazily; others must be sorted
    /// whenever the `view_position` moves.
    /// You may call [`self.needs_depth_sorting()`][MeshMeta::needs_depth_sorting] to efficiently
    /// check whether this mesh needs sorting, without needing `&mut` access.
    ///
    /// Returns the changed range of indices, if any, and diagnostic information.
    //---
    // TODO: In order to realize the potential of `MeshMeta`, we need to make it possible to
    // perform this operation using only `MeshMeta` and data slices instead of `SpaceMesh`.
    pub fn depth_sort_for_view(
        &mut self,
        viewpoint_class: ViewpointClass,
        view_position: Position,
    ) -> crate::DepthSortResult {
        let range = self.transparent_range(viewpoint_class);
        depth_sorting::dynamic_depth_sort_for_view::<M>(
            &self.vertices.0,
            self.indices.as_mut_slice(range),
            viewpoint_class,
            view_position,
            &mut self.meta.ngm.transparent[viewpoint_class.to_index()],
            self.meta.ngm.has_non_rect_transparency,
        )
    }
}

impl<M: MeshTypes> ops::Deref for SpaceMesh<M> {
    type Target = MeshMeta<M>;

    fn deref(&self) -> &Self::Target {
        &self.meta
    }
}

impl<M: MeshTypes> PartialEq for SpaceMesh<M> {
    fn eq(&self, other: &Self) -> bool {
        let Self {
            vertices,
            indices,
            meta,
        } = self;
        *vertices == other.vertices && *indices == other.indices && *meta == other.meta
    }
}

impl<M: MeshTypes> fmt::Debug for SpaceMesh<M> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self {
            vertices,
            indices,
            meta,
        } = self;
        let mut s = f.debug_struct("SpaceMesh");
        s.field("vertices", crate::debug_fmt_vertices(vertices));
        s.field("indices", indices);
        s.field("meta", meta);
        s.finish()
    }
}

impl<M: MeshTypes> Clone for SpaceMesh<M> {
    fn clone(&self) -> Self {
        Self {
            vertices: self.vertices.clone(),
            indices: self.indices.clone(),
            meta: self.meta.clone(),
        }
    }
}

impl<M: MeshTypes> HeapUsage for SpaceMesh<M> {
    fn heap_bytes_owned(&self) -> usize {
        let Self {
            vertices,
            indices,
            meta,
        } = self;
        vertices.0.heap_bytes_owned()
            + vertices.1.heap_bytes_owned()
            + indices.heap_bytes_owned()
            + meta.heap_bytes_owned()
    }
}

/// Copy and adjust vertices from a [`BlockMesh`] into the storage of a [`SpaceMesh`].
///
/// This does not perform depth sorting and does not account for mesh or texture dependencies.
///
/// * `block_mesh` is the input mesh to copy.
/// * `cube` is the position passed to `V::instantiate_block()`.
/// * `vertices`, `opaque_indices`, and `transparent_indices` are the destination to append to.
/// * `meta`’s `bounding_box` and `has_non_rect_transparency` will be updated.
///   Its index ranges, `flaws` and `textures_used` will not be updated.
/// * `neighbor_is_fully_opaque` is called to determine whether this block's faces are
///   obscured. It is a function so that lookups can be skipped if their answer would
///   make no difference.
///
/// # Errors
///
/// Returns [`OutOfMemory`] if:
///
/// * an allocation fails, or
/// * the mesh would contain more than [`u32::MAX`] vertices.
///   (This is not strictly a memory allocation error, but it needs to be handled similarly.)
#[inline(always)] // mesh benchmarks show 2-5% speedup vs. no inline attribute
fn write_block_mesh_to_space_mesh<M: MeshTypes>(
    block_mesh: &BlockMesh<M>,
    translation: Cube,
    vertices: &mut (Vec<M::Vertex>, Vec<<M::Vertex as Vertex>::SecondaryData>),
    opaque_indices: &mut IndexVecDeque,
    transparent_indices: &mut FaceMap<IndexVec>,
    meta: &mut MeshMeta<M>,
    output_index_count: &mut u32,
    limit_indices_per_mesh: u32,
    mut neighbor_is_fully_opaque: impl FnMut(Face, &mut MeshMeta<M>) -> Result<bool, OutOfMemory>,
) -> Result<(), TooComplex> {
    if block_mesh.is_empty() {
        return Ok(());
    }

    let new_index_count: u32 = output_index_count.saturating_add(block_mesh.count_indices()); // TODO: shouldn't need to cast
    if new_index_count > limit_indices_per_mesh {
        meta.ngm.flaws.insert(Flaws::TOO_COMPLEX);
        return Err(TooComplex::TooManyIndices);
    }
    *output_index_count = new_index_count;

    let first_new_vertex = vertices.0.len();

    let inst = M::Vertex::instantiate_block(translation);
    let bb_translation = translation.lower_bounds().to_f32().to_vector().cast_unit::<MeshRel>();

    for (face, on_block_face, sub_mesh) in block_mesh.all_sub_meshes_keyed() {
        if sub_mesh.is_empty() {
            // Nothing to do; skip the neighbor check.
            continue;
        }
        if on_block_face && neighbor_is_fully_opaque(face, meta)? {
            // Skip face fully obscured by a neighbor.
            continue;
        }

        // unreachable because all appending to the mesh will have checked this condition already
        let index_offset: u32 = vertices.0.len().try_into().expect("unreachable index overflow");

        if index_offset.checked_add(sub_mesh.vertices.0.len() as u32).is_none() {
            // The mesh has sufficient vertices that it is impossible to refer to them all with
            // a single 32-bit index buffer. Also, something has probably gone horribly wrong.
            // Stop before we overflow the index arithmetic.
            //
            // Strictly speaking, this check is too strong, because we could have a mesh with
            // exactly 2³² vertices, such that the index of the last vertex is 2³² − 1, but that
            // is not a case worth bothering to support.
            return Err(TooComplex::TooManyVertices);
        }

        // Update fields that summarize the contents, *before* we fallibly insert those contents.
        // (Having these be too broad is less bad than having them be too narrow.)
        meta.ngm.has_non_rect_transparency |= sub_mesh.has_non_rect_transparency;
        meta.ngm.bounding_box.union_mut(sub_mesh.bounding_box.translate(bb_translation));

        // Copy vertices.
        // They will be translated to the block position later.
        reserve_vertices(vertices, sub_mesh.vertices.0.len())?;
        vertices.0.extend(sub_mesh.vertices.0.iter());
        vertices.1.extend(sub_mesh.vertices.1.iter());

        opaque_indices.ixtend_with_offset_and_direction(
            sub_mesh.indices_opaque.as_slice(..),
            index_offset,
            face.is_positive(),
        )?;
        transparent_indices[face]
            .ixtend_with_offset(sub_mesh.indices_transparent.as_slice(..), index_offset)?;
    }

    // “Instantiate” the vertices: translate them to their position in the space.
    // When doing this, they are chunked into fixed-size batches to encourage optimizations
    // (autovectorization and unrolling).
    //
    // TODO: If we fail partway through, this doesn’t run and vertices will be left in the
    // uninstantiated state; fix that.
    {
        let (v_chunks, v_remainder) = vertices.0[first_new_vertex..].as_chunks_mut::<8>();
        for chunk in v_chunks {
            for vertex in chunk {
                vertex.instantiate_vertex(inst);
            }
        }
        for vertex in v_remainder {
            vertex.instantiate_vertex(inst);
        }
    }

    Ok(())
}

impl<M: MeshTypes> Default for SpaceMesh<M> {
    /// Construct an empty [`SpaceMesh`] which draws nothing.
    #[inline]
    fn default() -> Self {
        Self {
            vertices: Default::default(),
            indices: IndexVec::new(),
            meta: MeshMeta::default(),
        }
    }
}

// TODO: Replace this `From` with a `TryFrom` or an explicit method?
impl<M: MeshTypes> From<&BlockMesh<M>> for SpaceMesh<M> {
    /// Construct a `SpaceMesh` containing the given `BlockMesh`.
    ///
    /// The result will be identical to creating a [`Space`] with bounds
    /// `GridAab::ORIGIN_CUBE` and placing the block in it,
    /// but more efficient.
    fn from(block_mesh: &BlockMesh<M>) -> Self {
        fn inner<M: MeshTypes>(block_mesh: &BlockMesh<M>) -> Result<SpaceMesh<M>, TooComplex> {
            let vertex_count = block_mesh.all_sub_meshes().map(|sm| sm.vertices.0.len()).sum();

            let mut space_mesh = SpaceMesh {
                vertices: (
                    Vec::with_capacity(vertex_count),
                    Vec::with_capacity(vertex_count),
                ),
                indices: IndexVec::new(), // placeholder
                meta: MeshMeta {
                    ngm: MeshMetaNonGeneric {
                        opaque_range: Range::from(0..0),
                        transparent: [TransparentMeta::EMPTY; ViewpointClass::COUNT],
                        block_indices_used: BlockIndexSet::from_iter([0]),
                        has_non_rect_transparency: block_mesh
                            .all_sub_meshes()
                            .any(|sm| sm.has_non_rect_transparency),
                        bounding_box: block_mesh.bounding_box(),
                        flaws: block_mesh.flaws(),
                    },
                    textures_used: block_mesh.textures().to_vec(),
                },
            };

            let mut opaque_indices_deque = IndexVecDeque::from(IndexVec::with_capacity(
                block_mesh.all_sub_meshes().map(|sm| sm.indices_opaque.len()).sum(),
            )?);
            let mut transparent_indices: FaceMap<IndexVec> = FaceMap::default();

            write_block_mesh_to_space_mesh(
                block_mesh,
                Cube::ORIGIN,
                &mut space_mesh.vertices,
                &mut opaque_indices_deque,
                &mut transparent_indices,
                &mut space_mesh.meta, // partly redundant, but hard to skip
                &mut 0,
                IndexBound::MAX,
                |_, _| Ok(false),
            )?;
            space_mesh.store_indices_and_finish_compute(
                opaque_indices_deque,
                transparent_indices,
                IndexBound::MAX,
            )?;

            Ok(space_mesh)
        }

        inner(block_mesh).unwrap_or_else(|error| {
            let mut space_mesh = SpaceMesh::default();
            space_mesh.meta.ngm.flaws.insert(error.to_flaws());
            space_mesh
        })
    }
}

// -------------------------------------------------------------------------------------------------

pub(crate) struct Snapshot {
    data: Vol<Box<[BlockIndex]>>,
    /// Bounds of the original request, whereas the bounds of `data` may be smaller due to
    /// intersection with the space bounds.
    bounds: GridAab,
}
impl Snapshot {
    // TODO: To be used for background meshing <https://github.com/kpreid/all-is-cubes/issues/472>
    #[expect(dead_code)]
    pub(crate) fn new(space: &Space, bounds: GridAab) -> Snapshot {
        let expanded_bounds = bounds
            .expand(FaceMap::splat(1))
            .intersection_box(space.bounds())
            .unwrap_or(GridAab::ORIGIN_EMPTY);
        Snapshot {
            data: space.extract(expanded_bounds, |e| e.block_index()),
            bounds,
        }
    }

    pub(crate) fn get(&self, cube: Cube) -> Option<BlockIndex> {
        self.data.get(cube).copied()
    }
}

/// Source of [`BlockMesh`] values to be assembled into a [`SpaceMesh`].
///
/// This trait allows the caller of [`SpaceMesh::compute()`] to provide an implementation
/// which, for example, lazily computes meshes, detects which meshes have been used, or
/// excludes certain blocks from the mesh.
pub trait GetBlockMesh<'a, M: MeshTypes> {
    /// Returns a mesh which depicts the block which is the `index`-th element of
    /// [`Space::block_data()`] in the relevant [`Space`].
    ///
    /// This function should be idempotent, at least within a single invocation of
    /// [`SpaceMesh::compute()`] to which it was given; identical inputs should
    /// produce identical meshes. If this is not the case, then the resulting [`SpaceMesh`]
    /// may have inconsistent properties such as gaps where block faces were presumed to be hidden.
    ///
    /// # `primary` and optional return
    ///
    /// The `primary` parameter will be `true` exactly once per cube in the meshed region,
    /// per call to [`SpaceMesh::compute()`], and the block mesh returned at that time will be the
    /// mesh actually included in the produced [`SpaceMesh`]. All other calls will be for consulting
    /// neighbors' obscuring faces for culling.
    ///
    /// Thus, for example, the implementation may choose to record the presence of a particular
    /// block to perform additional or substitute rendering separate from the computed mesh.
    /// In the case of substitute rendering, it should return `None`, which is equivalent to
    /// returning [`BlockMesh::EMPTY_REF`] except that the mesh will not be included in
    /// [`MeshMeta::iter_blocks_used()`] — essentially, the cube will be treated as if it is
    /// excluded from the region covered by the mesh.
    ///
    /// # Errors and panics
    ///
    /// If the block index is out of range (which should not happen unless the [`Space`]
    /// being meshed is inconsistent with the state of this [`GetBlockMesh`] implementor),
    /// then the implementation may at its choice return whatever mesh it wishes to display
    /// instead, or panic if this suits the particular mesh generation application.
    ///
    /// Note that the returned [`BlockMesh`] may have [`Flaws`] which will be incorporated
    /// into the [`SpaceMesh`]'s flaws.
    fn get_block_mesh(
        &mut self,
        index: BlockIndex,
        cube: Cube,
        primary: bool,
    ) -> Option<&'a BlockMesh<M>>;
}

/// Basic implementation of [`GetBlockMesh`] for any slice of meshes.
impl<'a, M: MeshTypes> GetBlockMesh<'a, M> for &'a [BlockMesh<M>] {
    fn get_block_mesh(
        &mut self,
        index: BlockIndex,
        #[expect(unused)] cube: Cube,
        #[expect(unused)] primary: bool,
    ) -> Option<&'a BlockMesh<M>> {
        // TODO: Consider changing this out-of-bounds behavior to either panic or return a mesh with
        // some `Flaws` set.

        Some(<[_]>::get(self, usize::from(index)).unwrap_or(BlockMesh::<M>::EMPTY_REF))
    }
}

// -------------------------------------------------------------------------------------------------

/// Index ranges and other metadata about a [`SpaceMesh`], excluding the vertices and indices
/// themselves.
///
/// This type may be used to store the required information to render a mesh that has been
/// copied to GPU memory, without storing an extra copy of the vertex and index data.
///
/// In addition to index data, it contains the [`texture::Tile`]s of type `T` for the mesh,
/// so as to keep them allocated. (Therefore, this type is not [`Copy`].)
pub struct MeshMeta<M: MeshTypes> {
    ngm: MeshMetaNonGeneric,

    /// Texture tiles used by the vertices; holding these objects is intended to ensure
    /// the texture coordinates remain allocated to the intended texels.
    textures_used: Vec<M::Tile>,
}

/// Data kept by [`MeshMeta`] that doesn’t depend on [`MeshTypes`], split out to encourage
/// non-generic code.
#[derive(Clone)]
struct MeshMetaNonGeneric {
    /// Where in the index vector the triangles with no partial transparency are arranged.
    opaque_range: Range<IndexBound>,

    /// Ranges of index data for all partially-transparent triangles, sorted by depth
    /// as documented in [`Self::transparent_range()`], and other information to assist
    /// the depth sorting process.
    ///
    /// The indices of this array are those produced by [`ViewpointClass::to_index()`].
    transparent: [TransparentMeta; ViewpointClass::COUNT],

    /// Set of all [`BlockIndex`]es whose [`BlockMesh`]es were incorporated into this mesh.
    block_indices_used: BlockIndexSet,

    /// Whether the transparent triangles of this mesh include any that are not guaranteed to be
    /// in the form of pairs of consecutive triangles that form rectangles.
    ///
    /// This is used to determine whether depth sorting can get away with sorting rectangles instead
    /// of triangles (halving the number of items to sort).
    has_non_rect_transparency: bool,

    /// Bounding box of this mesh’s vertices.
    bounding_box: Aabbs,

    /// Flaws in this mesh, that should be reported as flaws in any rendering containing it.
    //
    // TODO: evaluate whether we should have a dedicated `MeshFlaws`, once we have seen how
    // this works out.
    flaws: Flaws,
}

impl<M: MeshTypes> MeshMeta<M> {
    /// Returns the bounding box of this mesh’s vertices.
    ///
    /// Note that this bounding box is not the same as the bounding box of non-fully-transparent
    /// voxels in the scene; it does not include interior volumes which are omitted from the mesh
    /// by hidden face culling.
    pub fn bounding_box(&self) -> Aabbs {
        self.ngm.bounding_box
    }

    /// Reports any flaws in this mesh: reasons why using it to create a rendering would
    /// fail to accurately represent the scene.
    pub fn flaws(&self) -> Flaws {
        self.ngm.flaws
    }

    /// The range of index data which contains the triangles with only alpha values
    /// of 0 or 1 and therefore may be drawn using a depth buffer rather than sorting.
    #[inline]
    pub fn opaque_range(&self) -> Range<usize> {
        self.ngm.opaque_range()
    }

    /// Returns a range of index data which contains the triangles with alpha values other
    /// than 0 and 1 which therefore must be drawn with consideration for ordering.
    ///
    /// There are multiple such ranges providing different orderings depending on the viewpoint.
    /// Certain classes require dynamic (viewpoint-dependent, frame-by-frame) sorting, and others
    /// are sorted lazily when needed.
    /// In either case, you should call [`SpaceMesh::depth_sort_for_view()`] before drawing.
    /// [`needs_depth_sorting()`][Self::needs_depth_sorting] reports whether this is necessary.
    #[inline]
    pub fn transparent_range(&self, viewpoint_class: ViewpointClass) -> Range<usize> {
        self.ngm.transparent_range(viewpoint_class)
    }

    /// Returns whether [`SpaceMesh::depth_sort_for_view()`] would have anything to do if called
    /// with the same parameters.
    #[inline]
    pub fn needs_depth_sorting(
        &self,
        viewpoint_class: ViewpointClass,
        view_position: Position,
    ) -> bool {
        self.ngm.needs_depth_sorting(viewpoint_class, view_position)
    }

    /// Returns whether there is any circumstance at all under which depth sorting might be
    /// required for this mesh, without consideration for the camera position.
    #[inline] // trivial wrapper
    pub fn needs_depth_sorting_somewhere(&self) -> bool {
        self.ngm.needs_depth_sorting_somewhere()
    }

    /// Returns the region for which this mesh has been depth sorted.
    ///
    /// Special cases of note:
    ///
    /// * The result is [`Aabb::EMPTY`] if sorting has not yet been performed.
    /// * The result is [`Aabb::EVERYWHERE`] if the mesh has no content requiring sorting.
    /// * Otherwise, it will always be bounded by the
    ///   [volume `viewpoint_class` applies to][ViewpointClass::region_of_applicability].
    #[cfg_attr(not(any(feature = "dynamic", test)), expect(dead_code))]
    #[inline]
    pub(crate) fn depth_sort_validity(&self, viewpoint_class: ViewpointClass) -> Aabb {
        self.ngm.depth_sort_validity(viewpoint_class)
    }

    /// Returns an iterator over all of the block indices in the [`Space`] that occurred
    /// in the region this mesh was constructed from.
    ///
    /// This may be used to determine when to invalidate this mesh because a block it
    /// contains has changed its definition.
    ///
    /// If [`GetBlockMesh::get_block_mesh()`] returned [`None`] for a block index when this mesh
    /// was being computed, that block index is not included here.
    #[inline]
    pub fn iter_blocks_used(&self) -> impl Iterator<Item = BlockIndex> + '_ {
        self.ngm.block_indices_used.iter()
    }

    /// Returns every texture allocation used by this mesh.
    #[inline]
    pub fn textures_used(&self) -> &[M::Tile] {
        &self.textures_used
    }

    /// Returns the union of [`Channels`] that are [reported by][crate::texture::Tile::channels]
    /// the texture allocations used by this mesh.
    pub fn texture_channels_used(&self) -> Option<Channels> {
        self.textures_used()
            .iter()
            .map(crate::texture::Tile::channels)
            .reduce(Channels::union)
    }

    /// Overwrite `self` with [`MeshMeta::default()`].
    fn clear(&mut self) {
        let Self {
            ngm: ng,
            textures_used,
        } = self;
        ng.clear();
        textures_used.clear();
    }
}

impl MeshMetaNonGeneric {
    // Note that this must be consistent with `MeshMeta::clear()`.
    const DEFAULT: Self = MeshMetaNonGeneric {
        opaque_range: Range { start: 0, end: 0 },
        transparent: [TransparentMeta::EMPTY; ViewpointClass::COUNT],
        block_indices_used: BlockIndexSet::new(),
        has_non_rect_transparency: false,
        bounding_box: Aabbs::EMPTY,
        flaws: Flaws::empty(),
    };

    #[inline]
    fn opaque_range(&self) -> Range<usize> {
        index_range_to_usize(self.opaque_range)
    }

    #[inline]
    fn transparent_range(&self, viewpoint_class: ViewpointClass) -> Range<usize> {
        index_range_to_usize(self.transparent[viewpoint_class.to_index()].index_range)
    }

    #[inline]
    fn needs_depth_sorting(
        &self,
        viewpoint_class: ViewpointClass,
        view_position: Position,
    ) -> bool {
        let tm = &self.transparent[viewpoint_class.to_index()];
        tm.needs_static_sort() || !tm.depth_sort_validity.contains(view_position)
    }

    #[cfg_attr(not(any(feature = "dynamic", test)), expect(dead_code))]
    #[inline]
    fn depth_sort_validity(&self, viewpoint_class: ViewpointClass) -> Aabb {
        self.transparent[viewpoint_class.to_index()]
            .depth_sort_validity
            .intersection(viewpoint_class.region_of_applicability(self.bounding_box.transparent))
    }

    #[inline]
    fn needs_depth_sorting_somewhere(&self) -> bool {
        TransparentMeta::needs_depth_sorting_somewhere(&self.transparent)
    }

    fn clear(&mut self) {
        let Self {
            opaque_range,
            transparent,
            block_indices_used,
            has_non_rect_transparency,
            bounding_box,
            flaws,
        } = self;
        *opaque_range = Range::from(0..0);
        *transparent = [TransparentMeta::EMPTY; ViewpointClass::COUNT];
        block_indices_used.clear();
        *has_non_rect_transparency = false;
        *bounding_box = Aabbs::EMPTY;
        *flaws = Flaws::empty();
    }
}

impl<M: MeshTypes> Default for MeshMeta<M> {
    /// Construct an empty [`MeshMeta`] which designates nothing (using the index range `0..0`).
    fn default() -> Self {
        // Note that this must be consistent with `MeshMeta::clear()`.
        const {
            Self {
                ngm: MeshMetaNonGeneric::DEFAULT,
                textures_used: Vec::new(),
            }
        }
    }
}

impl<M: MeshTypes> PartialEq for MeshMeta<M> {
    fn eq(&self, other: &Self) -> bool {
        let Self {
            ngm: ng,
            textures_used,
        } = self;
        *ng == other.ngm && *textures_used == other.textures_used
    }
}

impl PartialEq for MeshMetaNonGeneric {
    fn eq(&self, other: &Self) -> bool {
        let Self {
            opaque_range,
            transparent,
            block_indices_used,
            has_non_rect_transparency,
            bounding_box,
            flaws,
        } = self;
        // sorted for likeihood of difference and cheapness
        *bounding_box == other.bounding_box
            && *opaque_range == other.opaque_range
            && *transparent == other.transparent
            && *block_indices_used == other.block_indices_used
            && *has_non_rect_transparency == other.has_non_rect_transparency
            && *flaws == other.flaws
    }
}

impl<M: MeshTypes> fmt::Debug for MeshMeta<M> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        struct ViewpointClassAsKey<'a>(&'a [TransparentMeta; ViewpointClass::COUNT]);
        impl fmt::Debug for ViewpointClassAsKey<'_> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                let mut dm = f.debug_map();
                for (i, value, key) in izip!(0.., self.0, ViewpointClass::exhaust()) {
                    debug_assert_eq!(key.to_index(), i);
                    dm.entry(&key, &value);
                }
                dm.finish()
            }
        }

        #[inline(never)]
        fn fmt_non_generic(
            f: &mut fmt::Formatter<'_>,
            ng: &MeshMetaNonGeneric,
            textures_used: &dyn fmt::Debug,
        ) -> fmt::Result {
            let MeshMetaNonGeneric {
                opaque_range,
                transparent,
                block_indices_used,
                has_non_rect_transparency,
                bounding_box,
                flaws,
            } = ng;
            f.debug_struct("MeshMeta")
                .field("opaque_range", opaque_range)
                .field("transparent", &ViewpointClassAsKey(transparent))
                .field("block_indices_used", block_indices_used)
                .field("textures_used", textures_used)
                .field("has_non_rect_transparency", has_non_rect_transparency)
                .field("bounding_box", bounding_box)
                .field("flaws", &DebugAsDisplay(flaws))
                .finish()
        }

        let Self {
            ngm: ng,
            textures_used,
        } = self;
        fmt_non_generic(f, ng, &textures_used)
    }
}

impl<M: MeshTypes> Clone for MeshMeta<M> {
    fn clone(&self) -> Self {
        Self {
            ngm: self.ngm.clone(),
            textures_used: self.textures_used.clone(),
        }
    }
}

impl<M: MeshTypes> HeapUsage for MeshMeta<M> {
    fn heap_bytes_owned(&self) -> usize {
        let Self { ngm, textures_used } = self;
        // texture handles’ own heap memory is not counted
        ngm.heap_bytes_owned() + heap::capacity_bytes(textures_used)
    }
}

impl HeapUsage for MeshMetaNonGeneric {
    #[inline(never)]
    fn heap_bytes_owned(&self) -> usize {
        let Self {
            opaque_range,
            transparent,
            block_indices_used,
            has_non_rect_transparency,
            bounding_box,
            flaws,
        } = self;
        opaque_range.heap_bytes_owned()
            + transparent.heap_bytes_owned()
            + block_indices_used.heap_bytes_owned()
            + has_non_rect_transparency.heap_bytes_owned()
            + bounding_box.heap_bytes_owned()
            + flaws.heap_bytes_owned()
    }
}
// -------------------------------------------------------------------------------------------------

/// Component of [`MeshMeta`] describing the mesh’s contents under a specific [`ViewpointClass`].
#[derive(Clone, Eq, PartialEq)]
pub(crate) struct TransparentMeta {
    /// Range of the mesh’s indices that should be *drawn* to draw its transparent parts in this
    /// viewpoint class. Each [`ViewpointClass`] has a non-overlapping range.
    pub(crate) index_range: Range<IndexBound>,

    /// Volume within which the current depth sort of the indices stored within `self.index_range`
    /// is still valid and does not need to be redone.
    ///
    /// This field is updated by, and used as an early exit within, [`crate::depth_sorting`].
    ///
    /// * If this is equal to [`Aabb::EMPTY`] and `dynamic_sub_ranges` is empty,
    ///   then no sorting at all has yet been done;
    ///   in particular, the “static” sort must be performed to set up the coarse ordering and
    ///   initialize `dynamic_sub_ranges`.
    /// * If this is equal to [`Aabb::EVERYWHERE`], then either there is no transparent content
    ///   (`self.index_range.is_empty()`) or it is too simple to require depth sorting (under
    ///   this specific [`ViewpointClass`]).
    ///   (Note that [`MeshMeta::needs_depth_sorting_somewhere()`] depends on this being
    ///   `EVERYWHERE` rather than anything smaller.)
    /// * Otherwise, this box should be used to decide whether sorting must be redone based on
    ///   whether the viewpoint is outside it. This box *may* be larger than the region which
    ///   [`ViewpointClass::from_view_of_aabb()`] would assign to this viewpoint class.
    pub(crate) depth_sort_validity: Aabb,

    /// Ranges of mesh indices, within (relative to) `self.index_range`,
    /// which need to be individually sorted whenever the viewpoint moves out of
    /// `self.depth_sort_validity`.
    ///
    /// * The ranges are always non-overlapping and in ascending order.
    /// * Each range is always non-empty.
    /// * `dynamic_sub_ranges` as a whole may be empty, indicating either:
    ///   * it has not yet been computed (and `depth_sort_validity == Aabb::EMPTY`), or
    ///   * dynamic sorting is never needed (e.g. because there is only one transparent box in
    ///     the mesh).
    pub(crate) dynamic_sub_ranges: DynamicSubRanges,
}

impl TransparentMeta {
    const EMPTY: Self = Self {
        index_range: Range { start: 0, end: 0 },
        // If there is nothing to sort, then it's always sorted!
        depth_sort_validity: Aabb::EVERYWHERE,
        dynamic_sub_ranges: SmallVec::new(),
    };

    pub(crate) fn needs_static_sort(&self) -> bool {
        self.depth_sort_validity == Aabb::EMPTY && self.dynamic_sub_ranges.is_empty()
    }

    /// Returns whether there is any circumstance at all under which depth sorting might be
    /// required for this mesh, without consideration for the camera position.
    ///
    /// This will always be true when [`Self::needs_static_sort()`] is.
    #[inline(never)]
    fn needs_depth_sorting_somewhere(transparent_metas: &[TransparentMeta; 27]) -> bool {
        transparent_metas.iter().any(|tm| tm.depth_sort_validity != Aabb::EVERYWHERE)
    }

    #[allow(dead_code, reason = "used conditionally")]
    fn consistency_check(&self, viewpoint_class: ViewpointClass, transparent_bounds: Aabb) {
        let &Self {
            index_range,
            depth_sort_validity,
            ref dynamic_sub_ranges,
        } = self;

        for (i, sub_range) in dynamic_sub_ranges.iter().enumerate() {
            assert!(
                !sub_range.is_empty() && sub_range.end <= index_range_len(index_range),
                "sub-range {i} of {range_count}, {sub_range:?}, \
                is empty or does not fit in index range {index_range:?}",
                range_count = dynamic_sub_ranges.len(),
            );
        }

        assert!(dynamic_sub_ranges.is_sorted_by(|a, b| a.end <= b.start));

        // Check that `depth_sort_validity` is not larger than the volume in which its
        // `ViewpointClass` applies (except for the special cases mentioned in its documentation).
        if !depth_sort_validity.is_empty() {
            let viewpoint_region = viewpoint_class.region_of_applicability(transparent_bounds);
            assert!(
                viewpoint_region.contains_aabb(depth_sort_validity)
                    || depth_sort_validity == Aabb::EVERYWHERE,
                "viewpoint class {viewpoint_class:?} \
                depth_sort_validity {depth_sort_validity:?} \
                around transparent bounds {transparent_bounds:?} \
                is larger than the region of that class {viewpoint_region:?}"
            );
        }
    }
}

impl fmt::Debug for TransparentMeta {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self {
            index_range,
            depth_sort_validity,
            dynamic_sub_ranges,
        } = self;
        // Compact formatting that will end up on one line if the validity is trivial
        write!(f, "{index_range:?} ")?;

        if self.needs_static_sort() {
            write!(f, "unsorted")?;
        } else {
            if dynamic_sub_ranges.len() <= 1 {
                write!(f, "{dynamic_sub_ranges:?}")?;
            } else {
                write!(f, "{dynamic_sub_ranges:#?}")?;
            }
            write!(f, " sorted for {depth_sort_validity:?}")?;
        }
        Ok(())
    }
}

impl HeapUsage for TransparentMeta {
    fn heap_bytes_owned(&self) -> usize {
        let Self {
            index_range,
            depth_sort_validity,
            dynamic_sub_ranges,
        } = self;

        index_range.heap_bytes_owned()
            + depth_sort_validity.heap_bytes_owned()
            + heap::smallvec_capacity_bytes(dynamic_sub_ranges)
    }
}

// -------------------------------------------------------------------------------------------------

/// Type of [`TransparentMeta::dynamic_sub_ranges`].
type DynamicSubRanges = SmallVec<Range<IndexBound>, DYNAMIC_SUB_RANGE_SMALL_LEN>;

/// Chosen to fit as many elements as possible without increasing the overall size of the
/// `SmallVec`.
const DYNAMIC_SUB_RANGE_SMALL_LEN: usize =
    size_of::<(usize, *const ())>() / size_of::<Range<IndexBound>>();

/// Test that `DYNAMIC_SUB_RANGE_SMALL_LEN` is not too large.
const _: () = {
    debug_assert!(
        size_of::<DynamicSubRanges>() == size_of::<SmallVec<Range<IndexBound>, 1>>(),
        "DYNAMIC_SUB_RANGE_SMALL_LEN needs to be set smaller"
    );
};

// -------------------------------------------------------------------------------------------------

struct DebugAsDisplay<T>(T);
impl<T: fmt::Display> fmt::Debug for DebugAsDisplay<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

// -------------------------------------------------------------------------------------------------

/// See also [`super::tests`]. This module is for tests that are very specific to
/// [`SpaceMesh`] as a data type itself.
#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::{NoTextureMt, TexPoint, TextureMt, mesh_blocks_and_space};
    use crate::texture::NoTextures;
    use crate::{BlockVertex, block_meshes_for_space};
    use all_is_cubes::block;
    use all_is_cubes::math::{Aab, Rgba};
    use all_is_cubes::universe::Universe;
    use all_is_cubes_render::camera::GraphicsOptions;
    use alloc::format;
    use std::{dbg, println};

    type TestMesh = SpaceMesh<TextureMt>;

    #[cfg(fmt_debug = "full")]
    #[test]
    fn debug_empty() {
        let mesh = TestMesh::default();

        pretty_assertions::assert_eq!(
            format!("{mesh:#?}"),
            indoc::indoc! {
                "SpaceMesh {
                    vertices: [],
                    indices: U16[],
                    meta: MeshMeta {
                        opaque_range: 0..0,
                        transparent: {
                            −−−: 0..0 [] sorted for EVERYWHERE,
                            −−W: 0..0 [] sorted for EVERYWHERE,
                            −−+: 0..0 [] sorted for EVERYWHERE,
                            −W−: 0..0 [] sorted for EVERYWHERE,
                            −WW: 0..0 [] sorted for EVERYWHERE,
                            −W+: 0..0 [] sorted for EVERYWHERE,
                            −+−: 0..0 [] sorted for EVERYWHERE,
                            −+W: 0..0 [] sorted for EVERYWHERE,
                            −++: 0..0 [] sorted for EVERYWHERE,
                            W−−: 0..0 [] sorted for EVERYWHERE,
                            W−W: 0..0 [] sorted for EVERYWHERE,
                            W−+: 0..0 [] sorted for EVERYWHERE,
                            WW−: 0..0 [] sorted for EVERYWHERE,
                            WWW: 0..0 [] sorted for EVERYWHERE,
                            WW+: 0..0 [] sorted for EVERYWHERE,
                            W+−: 0..0 [] sorted for EVERYWHERE,
                            W+W: 0..0 [] sorted for EVERYWHERE,
                            W++: 0..0 [] sorted for EVERYWHERE,
                            +−−: 0..0 [] sorted for EVERYWHERE,
                            +−W: 0..0 [] sorted for EVERYWHERE,
                            +−+: 0..0 [] sorted for EVERYWHERE,
                            +W−: 0..0 [] sorted for EVERYWHERE,
                            +WW: 0..0 [] sorted for EVERYWHERE,
                            +W+: 0..0 [] sorted for EVERYWHERE,
                            ++−: 0..0 [] sorted for EVERYWHERE,
                            ++W: 0..0 [] sorted for EVERYWHERE,
                            +++: 0..0 [] sorted for EVERYWHERE,
                        },
                        block_indices_used: {},
                        textures_used: [],
                        has_non_rect_transparency: false,
                        bounding_box: Aabbs {
                            opaque: EMPTY,
                            transparent: EMPTY,
                        },
                        flaws: ,
                    },
                }"
            }
        );
    }

    #[cfg(fmt_debug = "full")]
    #[test]
    fn debug_opaque() {
        let (_, _, mesh) = mesh_blocks_and_space(
            &Space::builder(GridAab::ORIGIN_CUBE)
                .filled_with(block::from_color!(Rgba::WHITE))
                .build(),
        );

        pretty_assertions::assert_eq!(
            format!("{mesh:#?}"),
            indoc::indoc! {
                "SpaceMesh {
                    vertices: [
                        { p: (+0.000, +0.000, +0.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +0.000, +1.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +1.000, +0.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +1.000, +1.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +0.000, +0.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +0.000, +0.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +0.000, +1.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +0.000, +1.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +0.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +1.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +0.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +1.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +1.000, +0.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +1.000, +1.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +0.000, +0.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +0.000, +1.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +1.000, +0.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +1.000, +0.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +1.000, +1.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +1.000, +1.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +1.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+0.000, +0.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +1.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                        { p: (+1.000, +0.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 1.0)) },
                    ],
                    indices: U16[
                        20, 21, 22, 22, 21, 23,   16, 17, 18, 18, 17, 19,   12, 13, 14, 14, 13, 15, 
                         0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11, 
                    ],
                    meta: MeshMeta {
                        opaque_range: 0..36,
                        transparent: {
                            −−−: 36..36 [] sorted for EVERYWHERE,
                            −−W: 36..36 [] sorted for EVERYWHERE,
                            −−+: 36..36 [] sorted for EVERYWHERE,
                            −W−: 36..36 [] sorted for EVERYWHERE,
                            −WW: 36..36 [] sorted for EVERYWHERE,
                            −W+: 36..36 [] sorted for EVERYWHERE,
                            −+−: 36..36 [] sorted for EVERYWHERE,
                            −+W: 36..36 [] sorted for EVERYWHERE,
                            −++: 36..36 [] sorted for EVERYWHERE,
                            W−−: 36..36 [] sorted for EVERYWHERE,
                            W−W: 36..36 [] sorted for EVERYWHERE,
                            W−+: 36..36 [] sorted for EVERYWHERE,
                            WW−: 36..36 [] sorted for EVERYWHERE,
                            WWW: 36..36 [] sorted for EVERYWHERE,
                            WW+: 36..36 [] sorted for EVERYWHERE,
                            W+−: 36..36 [] sorted for EVERYWHERE,
                            W+W: 36..36 [] sorted for EVERYWHERE,
                            W++: 36..36 [] sorted for EVERYWHERE,
                            +−−: 36..36 [] sorted for EVERYWHERE,
                            +−W: 36..36 [] sorted for EVERYWHERE,
                            +−+: 36..36 [] sorted for EVERYWHERE,
                            +W−: 36..36 [] sorted for EVERYWHERE,
                            +WW: 36..36 [] sorted for EVERYWHERE,
                            +W+: 36..36 [] sorted for EVERYWHERE,
                            ++−: 36..36 [] sorted for EVERYWHERE,
                            ++W: 36..36 [] sorted for EVERYWHERE,
                            +++: 36..36 [] sorted for EVERYWHERE,
                        },
                        block_indices_used: {
                            0,
                        },
                        textures_used: [],
                        has_non_rect_transparency: false,
                        bounding_box: Aabbs {
                            opaque: Aabb(
                                0.0..=1.0,
                                0.0..=1.0,
                                0.0..=1.0,
                            ),
                            transparent: EMPTY,
                        },
                        flaws: ,
                    },
                }"
            }
        );
    }

    #[cfg(fmt_debug = "full")]
    #[test]
    fn debug_transparent() {
        let (_, _, mut mesh) = mesh_blocks_and_space(
            &Space::builder(GridAab::ORIGIN_CUBE)
                .filled_with(block::from_color!(1.0, 1.0, 1.0, 0.5))
                .build(),
        );
        // Make two viewpoint classes sorted instead of unsorted, to exercise "static"
        // (no subranges) and "dynamic" (has subranges) cases.
        for view_point in [Position::splat(-1.), Position::new(-1., -1., 0.5)] {
            // TODO: this needing cast_unit() is an API deficiency
            _ = mesh.depth_sort_for_view(
                ViewpointClass::from_view_of_aabb(
                    view_point.to_f64().cast_unit(),
                    mesh.bounding_box().transparent,
                ),
                view_point,
            );
        }

        println!("{mesh:#?}");

        pretty_assertions::assert_eq!(
            format!("{mesh:#?}"),
            indoc::indoc! {
                "SpaceMesh {
                    vertices: [
                        { p: (+0.000, +0.000, +0.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +0.000, +1.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +1.000, +0.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +1.000, +1.000) n: NX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +0.000, +0.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +0.000, +0.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +0.000, +1.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +0.000, +1.000) n: NY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +0.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +1.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +0.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +1.000, +0.000) n: NZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +1.000, +0.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +1.000, +1.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +0.000, +0.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +0.000, +1.000) n: PX c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +1.000, +0.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +1.000, +0.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +1.000, +1.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +1.000, +1.000) n: PY c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +1.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+0.000, +0.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +1.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                        { p: (+1.000, +0.000, +1.000) n: PZ c: Solid(Rgba(1.0, 1.0, 1.0, 0.5)) },
                    ],
                    indices: U16[
                         8,  9, 10, 10,  9, 11,    4,  5,  6,  6,  5,  7,    0,  1,  2,  2,  1,  3, 
                         8,  9, 10, 10,  9, 11,   20, 21, 22, 22, 21, 23,    4,  5,  6,  6,  5,  7, 
                         0,  1,  2,  2,  1,  3,    0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7, 
                        20, 21, 22, 22, 21, 23,    0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7, 
                         8,  9, 10, 10,  9, 11,   16, 17, 18, 18, 17, 19,    0,  1,  2,  2,  1,  3, 
                         4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11,   16, 17, 18, 18, 17, 19, 
                        20, 21, 22, 22, 21, 23,    0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7, 
                        16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23,    0,  1,  2,  2,  1,  3, 
                         8,  9, 10, 10,  9, 11,   16, 17, 18, 18, 17, 19,    0,  1,  2,  2,  1,  3, 
                         8,  9, 10, 10,  9, 11,   16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23, 
                         0,  1,  2,  2,  1,  3,   16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23, 
                         0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11, 
                        12, 13, 14, 14, 13, 15,    0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7, 
                         8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15,   20, 21, 22, 22, 21, 23, 
                         0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7,   12, 13, 14, 14, 13, 15, 
                        20, 21, 22, 22, 21, 23,    0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7, 
                         8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19, 
                         0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11, 
                        12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23, 
                         0,  1,  2,  2,  1,  3,    4,  5,  6,  6,  5,  7,   12, 13, 14, 14, 13, 15, 
                        16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23,    0,  1,  2,  2,  1,  3, 
                         8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19, 
                         0,  1,  2,  2,  1,  3,    8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15, 
                        16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23,    0,  1,  2,  2,  1,  3, 
                        12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23, 
                         4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15, 
                         4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15, 
                        20, 21, 22, 22, 21, 23,    4,  5,  6,  6,  5,  7,   12, 13, 14, 14, 13, 15, 
                        20, 21, 22, 22, 21, 23,    4,  5,  6,  6,  5,  7,    8,  9, 10, 10,  9, 11, 
                        12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19,    4,  5,  6,  6,  5,  7, 
                         8,  9, 10, 10,  9, 11,   12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19, 
                        20, 21, 22, 22, 21, 23,    4,  5,  6,  6,  5,  7,   12, 13, 14, 14, 13, 15, 
                        16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23,    8,  9, 10, 10,  9, 11, 
                        12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19,    8,  9, 10, 10,  9, 11, 
                        12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23, 
                        12, 13, 14, 14, 13, 15,   16, 17, 18, 18, 17, 19,   20, 21, 22, 22, 21, 23, 
                    ],
                    meta: MeshMeta {
                        opaque_range: 0..0,
                        transparent: {
                            −−−: 0..18 [] sorted for EVERYWHERE,
                            −−W: 18..42 [0..12] sorted for Aabb(-inf..=0.0, -inf..=0.0, 0.0..=1.0),
                            −−+: 42..60 unsorted,
                            −W−: 60..84 unsorted,
                            −WW: 84..114 unsorted,
                            −W+: 114..138 unsorted,
                            −+−: 138..156 unsorted,
                            −+W: 156..180 unsorted,
                            −++: 180..198 unsorted,
                            W−−: 198..222 unsorted,
                            W−W: 222..252 unsorted,
                            W−+: 252..276 unsorted,
                            WW−: 276..306 unsorted,
                            WWW: 306..342 [0..36] sorted for EMPTY,
                            WW+: 342..372 unsorted,
                            W+−: 372..396 unsorted,
                            W+W: 396..426 unsorted,
                            W++: 426..450 unsorted,
                            +−−: 450..468 unsorted,
                            +−W: 468..492 unsorted,
                            +−+: 492..510 unsorted,
                            +W−: 510..534 unsorted,
                            +WW: 534..564 unsorted,
                            +W+: 564..588 unsorted,
                            ++−: 588..606 unsorted,
                            ++W: 606..630 unsorted,
                            +++: 630..648 unsorted,
                        },
                        block_indices_used: {
                            0,
                        },
                        textures_used: [],
                        has_non_rect_transparency: false,
                        bounding_box: Aabbs {
                            opaque: EMPTY,
                            transparent: Aabb(
                                0.0..=1.0,
                                0.0..=1.0,
                                0.0..=1.0,
                            ),
                        },
                        flaws: ,
                    },
                }"
            }
        );
    }

    /// Test that `default()` returns an empty mesh and the characteristics of such a mesh.
    #[test]
    fn default_is_empty() {
        let mesh = TestMesh::default();
        assert!(mesh.is_empty());
        assert_eq!(mesh.vertices(), (&[][..], &[][..]));
        assert_eq!(mesh.indices(), IndexSlice::U16(&[]));
        assert_eq!(mesh.opaque_range(), Range::from(0..0));
        assert_eq!(
            mesh.transparent_range(ViewpointClass::WITHIN),
            Range::from(0..0)
        );
        assert_eq!(mesh.textures_used(), &[]);
        assert_eq!(mesh.texture_channels_used(), None);
        assert_eq!(dbg!(mesh.total_byte_size()), size_of::<TestMesh>());
    }

    #[test]
    fn nonempty_properties() {
        let space = Space::builder(GridAab::ORIGIN_CUBE)
            .filled_with(block::from_color!(Rgba::WHITE))
            .build();
        let (_, _, mesh) = mesh_blocks_and_space(&space);

        assert_eq!(mesh.indices().len(), 6 /* faces */ * 6 /* vertices */);
        assert_eq!(mesh.textures_used(), &[]);
        assert_eq!(mesh.texture_channels_used(), None);

        let expected_data_size = size_of_val::<[BlockVertex<TexPoint>]>(mesh.vertices().0)
            + mesh.indices().as_bytes().len();

        let actual_size = dbg!(mesh.total_byte_size());
        assert!(actual_size > size_of::<TestMesh>() + expected_data_size);
        assert!(actual_size <= size_of::<TestMesh>() + expected_data_size * 3);
    }

    #[test]
    fn textured_properties() {
        let universe = &mut Universe::new();
        let [block] = all_is_cubes::content::make_some_voxel_blocks(universe);
        assert_eq!(
            crate::texture::needed_channels(
                block.evaluate(universe.read_ticket()).unwrap().voxels().read()
            ),
            Channels::ReflectanceEmission,
            "sanity check that the input data has emission"
        );
        let space = Space::builder(GridAab::ORIGIN_CUBE)
            .read_ticket(universe.read_ticket())
            .filled_with(block)
            .build();

        let (_, _, mesh) = mesh_blocks_and_space(&space);

        assert_eq!(mesh.indices().len(), 6 /* faces */ * 6 /* vertices */);
        assert_eq!(mesh.textures_used().len(), 1);
        assert_eq!(
            mesh.texture_channels_used(),
            // make_some_voxel_blocks() includes emission
            Some(Channels::ReflectanceEmission)
        );
    }

    #[test]
    fn slice_get_block_mesh_out_of_bounds() {
        let mut source: &[BlockMesh<TextureMt>] = &[];
        assert_eq!(
            source.get_block_mesh(10, Cube::ORIGIN, true),
            Some(BlockMesh::EMPTY_REF)
        );
    }

    #[test]
    fn bounding_box_excludes_hidden_faces() {
        let space = Space::builder(GridAab::from_lower_upper([0, 0, 0], [4, 4, 4]))
            .build_and_mutate(|m| {
                m.fill_uniform(
                    GridAab::from_lower_upper([0, 0, 0], [4, 2, 4]),
                    &block::from_color!(Rgba::WHITE),
                )
            })
            .unwrap();

        let mesh_region = GridAab::from_lower_upper([1, 1, 1], [3, 3, 3]);
        let options = &MeshOptions::new(&GraphicsOptions::default());
        let block_meshes = block_meshes_for_space(&space.read(), &NoTextures, options);
        let space_mesh: SpaceMesh<NoTextureMt> =
            SpaceMesh::new(&space.read(), mesh_region, options, &*block_meshes);

        // The mesh generated with these bounds has only a +Y face,
        // so the bounding box should reflect that, not including hidden faces.
        assert_eq!(
            space_mesh
                .bounding_box()
                .translate(mesh_region.lower_bounds().to_vector().to_f32().cast_unit()),
            Aabbs {
                opaque: Some(Aab::from_lower_upper([1., 2., 1.], [3., 2., 3.])).into(),
                transparent: Aabb::EMPTY
            },
        );
    }
}
