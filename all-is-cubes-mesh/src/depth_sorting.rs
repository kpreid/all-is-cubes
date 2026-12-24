//! Types and algorithms for depth sorting.

use alloc::vec::Vec;
use core::cmp::Ordering;
use core::iter;
use core::range::Range;

use descriptive_unwrap::ResultExt as _;
use exhaust::Exhaust as _;
use ordered_float::OrderedFloat;
use smallvec::SmallVec;

use all_is_cubes::euclid::Vector3D;
use all_is_cubes::math::{Face, FaceMap, range_len, u32size};

use crate::{
    Aabb, IndexBound, IndexInt, IndexSliceMut, IndexVec, Ixtend, MeshRel, MeshTypes, PosCoord,
    Position, TooComplex, TransparentMeta, Vertex, ViewpointClass, index_range_len,
    index_range_to_usize, viewpoint_class::Rel,
};

#[cfg(doc)]
use {
    crate::{MeshMeta, SpaceMesh},
    core::fmt,
};

// -------------------------------------------------------------------------------------------------

/// Outcome of [`SpaceMesh::depth_sort_for_view()`], specifying what changed.
#[derive(Clone, Debug, Eq, PartialEq)]
#[allow(clippy::exhaustive_structs)]
#[must_use]
pub struct DepthSortResult {
    /// If the order actually changed as a result of sorting, contains
    /// the range of the mesh’s indices which were modified by the depth sort operation.
    ///
    /// This may be used to determine, for example, whether the newly sorted indices need to be
    /// copied to a GPU buffer.
    pub changed: Option<Range<usize>>,

    /// Performance information about the sorting operation.
    pub info: DepthSortInfo,
}

/// Performance information returned by [`SpaceMesh::depth_sort_for_view()`].
///
/// Format this with [`fmt::Debug`] to see its information.
#[derive(Clone, Copy, Debug, Eq, PartialEq, derive_more::AddAssign)]
#[non_exhaustive]
pub struct DepthSortInfo {
    /// How many individual items (triangles or rectangles) were in the data to be sorted.
    #[doc(hidden)] // public for benchmark checking whether depth sorting happened as expected
    pub elements_sorted: usize,

    /// How many independent sorting operations were performed.
    ///
    /// All else being equal, it is better if this number is larger for a given `elements_sorted`,
    /// since the cost of sorting grows faster than linear.
    pub(crate) groups_sorted: usize,

    /// Number of lazy “static” sorting operations performed.
    /// These use a different comparison function and are only performed once per mesh per
    /// [`ViewpointClass`].
    pub(crate) static_groups_sorted: usize,
}

impl DepthSortResult {
    pub(crate) const NOTHING_CHANGED: Self = Self {
        changed: None,
        info: DepthSortInfo::DEFAULT,
    };
}

impl DepthSortInfo {
    const DEFAULT: Self = Self {
        elements_sorted: 0,
        groups_sorted: 0,
        static_groups_sorted: 0,
    };
}

impl Default for DepthSortInfo {
    fn default() -> Self {
        Self::DEFAULT
    }
}

// -------------------------------------------------------------------------------------------------

/// An individual depth-sortable item.
/// Implemented for array chunks of indices.
///
/// (This is not literally a GPU drawing primitive, but for our purposes it might as well be.)
trait Primitive: Copy + Sized {
    type Item: IndexInt;
    const LEN: IndexBound;
    /// Divide the slice reference into chunks. Panics if the slice is not divisible.
    fn as_chunks(slice: &[Self::Item]) -> &[Self];
    /// Divide the exclusive slice reference into chunks. Panics if the slice is not divisible.
    fn as_chunks_mut(slice: &mut [Self::Item]) -> &mut [Self];
    /// Return 3 indices which together form a bounding box for the primitive.
    fn indices_for_sorting(&self) -> [Self::Item; 3];
}
/// Rectangles (made of 2 triangles).
/// Note that this does not work for general quadrilaterals because
/// the full bounding box would not be considered.
impl<Ix: IndexInt> Primitive for [Ix; 6] {
    type Item = Ix;
    const LEN: IndexBound = 6;
    fn as_chunks(slice: &[Self::Item]) -> &[Self] {
        let (rects, rest) = slice.as_chunks();
        assert_eq!(
            rest.len(),
            0,
            "expected an index list divisible into rectangles"
        );
        rects
    }
    fn as_chunks_mut(slice: &mut [Self::Item]) -> &mut [Self] {
        let (rects, rest) = slice.as_chunks_mut();
        assert_eq!(
            rest.len(),
            0,
            "expected an index list divisible into rectangles"
        );
        rects
    }

    fn indices_for_sorting(&self) -> [Ix; 3] {
        [self[0], self[1], self[2]]
    }
}
/// Triangles.
impl<Ix: IndexInt> Primitive for [Ix; 3] {
    type Item = Ix;
    const LEN: IndexBound = 3;
    fn as_chunks(slice: &[Self::Item]) -> &[Self] {
        let (tris, rest) = slice.as_chunks();
        assert_eq!(
            rest.len(),
            0,
            "expected an index list divisible into triangles"
        );
        tris
    }
    fn as_chunks_mut(slice: &mut [Self::Item]) -> &mut [Self] {
        let (tris, rest) = slice.as_chunks_mut();
        assert_eq!(
            rest.len(),
            0,
            "expected an index list divisible into triangles"
        );
        tris
    }

    fn indices_for_sorting(&self) -> [Ix; 3] {
        *self
    }
}

// -------------------------------------------------------------------------------------------------

/// Called by `SpaceMesh::store_indices_and_finish_compute()` to cull and store the indices of
/// transparent triangles in preparation for depth sorting them later.
///
/// Reads the contents of `transparent_indices`, apppends culled copies to `indices`, and updates
/// `transparent_meta` to specify where the copies are located.
///
/// If `indices_out.len()` would exceed `limit_indices`, stops copying and returns
/// [`TooComplex::TooManyIndices`].
#[allow(clippy::needless_pass_by_value, reason = "used exactly once anyway")]
pub(crate) fn store_transparent_indices<M: MeshTypes>(
    indices_out: &mut IndexVec,
    transparent_meta_out: &mut [TransparentMeta; ViewpointClass::COUNT],
    transparent_indices_in: FaceMap<IndexVec>,
    limit_indices: IndexBound,
) -> Result<(), TooComplex> {
    let input_index_count = transparent_indices_in.map_ref(|_, iv| iv.len()).sum();

    if !M::Vertex::WANTS_DEPTH_SORTING || transparent_indices_in.values().all(IndexVec::is_empty) {
        // Either there is nothing to sort (and all ranges will be length 0),
        // or the destination doesn't want sorting anyway. In either case, write the
        // indices once and fill out transparent_ranges with copies of that range.
        //
        // TODO: There is inadequate testing for this case (only the glTF export test catches if
        // these indices are missing or extra).

        if indices_out.len().saturating_add(input_index_count) > u32size(limit_indices) {
            return Err(TooComplex::TooManyIndices);
        }

        let index_range = ixtend_giving_range(indices_out, transparent_indices_in.values())?;
        transparent_meta_out.fill(TransparentMeta {
            index_range,
            depth_sort_validity: Aabb::EVERYWHERE,
            dynamic_sub_ranges: SmallVec::new(),
        });
        return Ok(());
    }

    // Prepare un-sorted, but culled, indices for each direction.
    for viewpoint_class in ViewpointClass::exhaust() {
        // Check if we are exceeding the limit.
        // Note that this check ignores culling and will therefore stop before the actual limit;
        // it’s not worth the performance cost of being precise.
        if indices_out.len().saturating_add(input_index_count) > u32size(limit_indices) {
            return Err(TooComplex::TooManyIndices);
        }

        let meta = &mut transparent_meta_out[viewpoint_class.to_index()];
        if viewpoint_class == ViewpointClass::WITHIN {
            // `WITHIN` is slightly different: nothing is culled, and we already know the
            // dynamic_sub_ranges and don’t have to defer to the lazy `static_sort()`.
            // TODO: We can improve slightly by culling faces that are on the outside surface
            // of the bounding box, which can never be visible from within.

            let index_range = ixtend_giving_range(indices_out, transparent_indices_in.values())?;
            debug_assert!(!index_range.is_empty());
            *meta = TransparentMeta {
                // Always dynamically sort everything.
                dynamic_sub_ranges: SmallVec::from_iter(iter::once(Range::from(
                    0..index_range_len(index_range),
                ))),
                // Haven't performed any sorting yet, so there is no region of validity.
                depth_sort_validity: Aabb::EMPTY,
                index_range,
            };
        } else {
            // Cull and copy indices into the main array.
            let index_range = ixtend_giving_range(
                indices_out,
                transparent_indices_in
                    .iter()
                    .filter(|&(face, _)| viewpoint_class.face_visible_from_here(face))
                    .map(|(_, index_vec)| index_vec),
            )?;
            *meta = TransparentMeta {
                depth_sort_validity: if index_range.is_empty() {
                    // Everything was culled, so no sorting needed.
                    Aabb::EVERYWHERE
                } else {
                    // Haven't performed any sorting yet, so there is no region of validity.
                    Aabb::EMPTY
                },
                // dynamic_sub_ranges will be computed when the sort is performed.
                dynamic_sub_ranges: SmallVec::new(),
                index_range,
            };
        }
    }
    Ok(())
}

/// Sort `indices` according to `viewpoint_class`, and determine which portions, if any,
/// need to be “dynamically” sorted later according to the exact view position; then write that
/// information into `meta`.
fn static_sort<V: Vertex, P: Primitive>(
    viewpoint_class: ViewpointClass,
    vertices: &[V],
    indices: &mut [P::Item],
    meta: &mut TransparentMeta,
) {
    debug_assert!(meta.dynamic_sub_ranges.is_empty());

    // This inverse() is because ... TODO: The old explanation was wrong but I'm not sure
    // what one is right
    let basis = viewpoint_class.sort_key_rotation().inverse().to_basis();

    let mut sortable_primitives: Vec<OrderedPrimitive<P>> =
        Vec::with_capacity(indices.len() / u32size(P::LEN));
    sortable_primitives.extend(
        P::as_chunks(indices)
            .iter()
            .map(|&indices_of_prim| OrderedPrimitive::new(indices_of_prim, vertices, basis)),
    );

    // Sort the vertices.
    // Note: Benchmarks show that `sort_by` is faster than `sort_unstable_by` for this.
    sortable_primitives.sort_by(OrderedPrimitive::cmp);

    // Copy the result of the sort back into the index slice.
    for (src, dst) in itertools::zip_eq(&sortable_primitives, P::as_chunks_mut(indices)) {
        *dst = src.indices;
    }

    // Figure out what ranges of this sorting result need to be sorted dynamically,
    // store them in `dynamic_sub_ranges`,
    // and update `depth_sort_validity` to reflect the new state.
    let within_on_axes = viewpoint_class.within_on_axes();
    match within_on_axes {
        _ if indices.is_empty() => {
            // There are no items to sort, so don't generate any range (that would be empty).
            // It is an invariant of `TransparentMeta` that `dynamic_sub_ranges` contains no
            // empty ranges.
            meta.depth_sort_validity = Aabb::EVERYWHERE;
        }
        0 => {
            // The static sort we have already done suffices.
            meta.depth_sort_validity = Aabb::EVERYWHERE;
        }
        3 => {
            // Everything must be sorted dynamically.
            // `store_transparent_indices()` should have marked this case as already eligible for
            // dynamic sorting, bypassing `static_sort()` entirely.
            unreachable!("should have skipped the static sort for WITHIN");
        }
        1 | 2 => {
            // Find non-overlapping ranges along the non-within axis, because we only need to.
            // do dynamic sort of things that overlap in that way.
            //
            // TODO: if within_on_axes = 1, then we have *two* non-within axes to work with.
            // We could take advantage of that by grouping by rectangles instead of on a line.

            let projection = basis.x;
            debug_assert_ne!(viewpoint_class.0[projection.axis()], Rel::Within);

            let mut prim_group: Range<IndexBound> = Range { start: 0, end: 1 }; // indices into sortable_primitives, not single indices!
            let mut group_upper_bound = sortable_primitives[0].min_max_on_axis(vertices, basis.x).1;
            for (i, prim) in iter::zip(0u32.., sortable_primitives[1..].iter()) {
                let (qmin, qmax) = prim.min_max_on_axis(vertices, basis.x);
                if qmin < group_upper_bound {
                    // Add this primitive to the group because it overlaps on the axis
                    prim_group.end = i + 1;
                    group_upper_bound = qmax;
                } else {
                    // Primitive does not overlap; finish the current group and start a new one.
                    if range_len(prim_group) > 1 {
                        meta.dynamic_sub_ranges.push(Range {
                            start: prim_group.start * P::LEN,
                            end: prim_group.end * P::LEN,
                        });
                    }
                    prim_group = Range {
                        start: i,
                        end: i + 1,
                    };
                    group_upper_bound = qmax;
                }
            }
            // Write the last group
            if range_len(prim_group) > 1 {
                meta.dynamic_sub_ranges.push(Range {
                    start: prim_group.start * P::LEN,
                    end: prim_group.end * P::LEN,
                });
            }

            if meta.dynamic_sub_ranges.is_empty() {
                // No sub-ranges requiring dynamic sorting exist.
                // Therefore, we have determined that our static sort is sufficient, and can mark
                // it as valid everywhere.
                meta.depth_sort_validity = Aabb::EVERYWHERE;
            } else {
                // We have determined what ranges require dynamic sorting, but
                // those ranges are not yet sorted, so there is no volume of validity.
                meta.depth_sort_validity = Aabb::EMPTY;
            }
        }
        4.. => unreachable!(),
    }

    // Ensure we have signaled initialization and won't sort again.
    debug_assert!(
        !meta.needs_static_sort(),
        "failed to mark mesh as having completed its static depth sort; \
        viewpoint_class = {viewpoint_class:?}, within_on_axes = {within_on_axes}, meta = {meta:#?}"
    );
}

/// Sort the existing indices of `indices[range]` for exactly the given view position.
///
/// This routine implements the “dynamic” depth sorting case, where the view position is within
/// the transparent mesh and therefore cannot be described using a [`ViewpointClass`] simplification.
///
/// Returns information including whether there was any change in ordering of the indices.
pub(crate) fn dynamic_depth_sort_for_view<M: MeshTypes>(
    vertices: &[M::Vertex],
    mut indices: IndexSliceMut<'_>,
    viewpoint_class: ViewpointClass,
    view_position: Position,
    meta: &mut TransparentMeta,
    has_non_rect_transparency: bool,
) -> DepthSortResult {
    if !M::Vertex::WANTS_DEPTH_SORTING {
        return DepthSortResult::NOTHING_CHANGED;
    }
    if meta.depth_sort_validity.contains(view_position) {
        // Previous dynamic sort is still valid.
        // TODO: report this vs. other exit cases in info
        return DepthSortResult::NOTHING_CHANGED;
    }

    // Check if we need to do our initial “static” sort.
    // If this has not been done, then `depth_sort_validity` is not initialized and we don't
    // know what to sort.
    let needs_static_sort = meta.needs_static_sort();
    if needs_static_sort {
        // let start_time = Instant::now();
        match (&mut indices, has_non_rect_transparency) {
            (IndexSliceMut::U16(indices), false) => {
                static_sort::<_, [u16; 6]>(viewpoint_class, vertices, indices, meta)
            }
            (IndexSliceMut::U32(indices), false) => {
                static_sort::<_, [u32; 6]>(viewpoint_class, vertices, indices, meta)
            }
            (IndexSliceMut::U16(indices), true) => {
                static_sort::<_, [u16; 3]>(viewpoint_class, vertices, indices, meta)
            }
            (IndexSliceMut::U32(indices), true) => {
                static_sort::<_, [u32; 3]>(viewpoint_class, vertices, indices, meta)
            }
        }
        // TODO: integrate this into DepthSortInfo instead
        // log::trace!(
        //     "static {viewpoint_class:?} sort took {time} and produced {ranges} ranges",
        //     time = start_time.elapsed().refmt(&ConciseDebug),
        //     ranges = meta.dynamic_sub_ranges.len(),
        // );
    }

    #[inline(never)] // save our inlining budget for the *contents* of this function
    fn generic_sort<M: MeshTypes, P: Primitive>(
        data: &mut [P::Item],
        positions: &[M::Vertex],
        view_position: Position,
        meta: &mut TransparentMeta,
    ) -> DepthSortResult {
        let mut prims_sorted = 0;
        let mut groups_sorted = 0;

        // Accumulator of the new region of validity of this sort.
        // This will be shrunk to exclude any position that crosses the plane of any surface of the
        // mesh. As long as the viewpoint doesn’t exit this box, the sorting is still valid.
        // (TODO: Prove this claim.)
        let mut new_validity = Aabb::EVERYWHERE;

        for sub_range in meta.dynamic_sub_ranges.iter().copied() {
            let data_slice: &mut [P::Item] = &mut data[index_range_to_usize(sub_range)];
            // We want to sort the primitives (rectangles or triangles),
            // so we reinterpret the slice as groups of indices.
            let primitives_slice: &mut [P] = P::as_chunks_mut(data_slice);

            primitives_slice.sort_unstable_by_key(
                #[inline]
                |indices| {
                    -OrderedFloat(manhattan_length(
                        view_position - midpoint(positions, *indices),
                    ))
                },
            );
            prims_sorted += primitives_slice.len();
            groups_sorted += 1;

            // Update the range of validity to not go past any of the sorted vertices.
            for &mut ix in data_slice {
                let vertex_position = M::Vertex::position(&positions[ix.to_slice_index()]);
                new_validity.exclude_beyond(vertex_position, view_position);
            }
        }

        meta.depth_sort_validity = new_validity;

        DepthSortResult {
            // Find start and end of the union of all dynamic_sub_ranges.
            changed: (match meta.dynamic_sub_ranges.as_slice() {
                [Range { start, end }] | [Range { start, .. }, .., Range { end, .. }] => {
                    let base = meta.index_range.start;
                    Some(index_range_to_usize(Range {
                        start: base + start,
                        end: base + end,
                    }))
                }
                [] => None,
            }),
            info: DepthSortInfo {
                elements_sorted: prims_sorted,
                groups_sorted,
                static_groups_sorted: 0,
            },
        }
    }

    let mut result = match (indices, has_non_rect_transparency) {
        (IndexSliceMut::U16(slice), false) => {
            generic_sort::<M, [u16; 6]>(slice, vertices, view_position, meta)
        }
        (IndexSliceMut::U32(slice), false) => {
            generic_sort::<M, [u32; 6]>(slice, vertices, view_position, meta)
        }
        (IndexSliceMut::U16(slice), true) => {
            generic_sort::<M, [u16; 3]>(slice, vertices, view_position, meta)
        }
        (IndexSliceMut::U32(slice), true) => {
            generic_sort::<M, [u32; 3]>(slice, vertices, view_position, meta)
        }
    };
    if needs_static_sort {
        // If we did a static sort, then all indices in the range changed,
        // not just the ones the dynamic sort touched.
        result.changed = Some(index_range_to_usize(meta.index_range));

        result.info.elements_sorted += range_len(meta.index_range);
        result.info.static_groups_sorted += 1;
    }
    result
}

// -------------------------------------------------------------------------------------------------

/// Temporary depth-sortable version of a single primitive (rectangle or triangle) extracted from an
/// [`IndexVec`].
///
/// This is used for “static” sorts which look like “sort on +X then +Z then -Y”, not for
/// “dynamic” sorts which use distance from a specific view point.
struct OrderedPrimitive<P> {
    /// Sort key. Derived from the vertices but not actually a point. Never contains NaN.
    order: [f32; 3],
    /// Original index data; an array of 3 or 6 indices. Not used in ordering.
    indices: P,
}
impl<P: Primitive> OrderedPrimitive<P> {
    #[inline(always)]
    fn new<V: Vertex>(primitive: P, vertices: &[V], basis: Vector3D<Face, ()>) -> Self {
        let midpoint = midpoint(vertices, primitive).to_vector();
        OrderedPrimitive {
            indices: primitive,
            order: [
                basis.x.dot(midpoint),
                basis.y.dot(midpoint),
                basis.z.dot(midpoint),
            ],
        }
    }

    /// Compare two primitives according to the desired sort order.
    ///
    /// This is not a [`PartialOrd`] implementation so that we don't have to follow the `Eq`
    /// consistency rules, which would be either weird (`Eq` ignoring `indices` which are the actual
    /// data we carry) or inefficient (comparing `indices` even though we don’t need to).
    #[inline(always)]
    fn cmp(&self, other: &Self) -> Ordering {
        assume_no_nan_cmp(self.order[0], other.order[0]).then_with(|| {
            assume_no_nan_cmp(self.order[1], other.order[1])
                .then_with(|| assume_no_nan_cmp(self.order[2], other.order[2]))
        })
    }

    #[inline(always)]
    fn min_max_on_axis<V: Vertex>(&self, vertices: &[V], direction: Face) -> (PosCoord, PosCoord) {
        // We only need to look at one of the two triangles,
        // because they have the same bounding rectangle.
        let [i0, i1, i2] = self.indices.indices_for_sorting();
        // This is unrolled because map()ing it might end up not inlining it, which would be very bad.
        let p0 = vertices[i0.to_slice_index()].position();
        let p1 = vertices[i1.to_slice_index()].position();
        let p2 = vertices[i2.to_slice_index()].position();
        let c0 = direction.dot(p0.to_vector());
        let c1 = direction.dot(p1.to_vector());
        let c2 = direction.dot(p2.to_vector());
        (c0.min(c1).min(c2), c0.max(c1).max(c2))
    }
}

/// Compute primitive midpoint from vertices, for depth sorting.
///
/// (The midpoint isn’t actually very meaningful to depth sorting, but it’s cheap to compute and,
/// AFAIK, correct in all the cases we currently care about.)
#[inline(always)] // the very hottest of inner loop code
fn midpoint<V: Vertex, P: Primitive>(vertices: &[V], indices: P) -> Position {
    // We only need to look at one of the two triangles,
    // because they have the same bounding rectangle.
    let [i0, i1, i2] = indices.indices_for_sorting();
    // This is unrolled because map()ing it might end up not inlining it, which would be very bad.
    let p0 = vertices[i0.to_slice_index()].position();
    let p1 = vertices[i1.to_slice_index()].position();
    let p2 = vertices[i2.to_slice_index()].position();
    // TODO: consider deleting the * 0.5 and scaling the view position by * 2.0 instead
    (p0.max(p1).max(p2) + p0.min(p1).min(p2).to_vector()) * 0.5
}

/// Repeated `storage.ixtend_without_offset(items)` plus reporting the added range of items.
///
/// This is a helper for [`store_transparent_indices()`], which needs to do this several times.
fn ixtend_giving_range<'a>(
    storage: &mut IndexVec,
    chunks: impl IntoIterator<Item = &'a IndexVec>,
) -> Result<Range<IndexBound>, TooComplex> {
    let start = u32::try_from(storage.len()).err_is_unreachable();
    for chunk in chunks {
        storage.ixtend_without_offset(chunk.as_slice(..))?;
    }
    let end = u32::try_from(storage.len()).map_err(|_| TooComplex::TooManyIndices)?;
    Ok(Range { start, end })
}

#[inline]
fn assume_no_nan_cmp(a: f32, b: f32) -> Ordering {
    // `unwrap_or()` because we expect a complete lack of NaNs, and if there are any, more things
    // are going to be broken than just this sort (so we don't need to detect it here by panicking).
    // Not having any panic branch improves the performance of the sort.
    PartialOrd::partial_cmp(&a, &b).unwrap_or(Ordering::Equal)
}

/// This is used for dynamic depth sorting as the “depth” to sort by, because it is more efficient
/// than [`Vector3D::square_length()`] for our purposes. It requires no multiplication and,
/// I suspect, creates fewer unnecessary ordering changes.
#[inline]
fn manhattan_length(v: Vector3D<PosCoord, MeshRel>) -> f32 {
    v.x.abs() + v.y.abs() + v.z.abs()
}

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::SpaceMesh;
    use crate::testing::TextureMt;
    use crate::viewpoint_class::Rel;
    use all_is_cubes::block;
    use all_is_cubes::euclid::{point3, vec3};
    use all_is_cubes::math::{Cube, GridAab};
    use all_is_cubes::space::Space;

    /// Tests that the expected [`DepthSortResult`] is produced under various conditions.
    /// Also serves as a smoke test for the `has_non_rect_transparency` case
    /// (checks that it doesn’t panic, but not that the actual sort is correct).
    #[macro_rules_attribute::apply(all_is_cubes::util::cartesian_product_test)]
    fn depth_sort_result_from_space_mesh(
        #[case(opaque = false)]
        #[case(transparent = true)]
        transparent: bool,
        #[case(rect = false)]
        #[case(non_rect = true)]
        force_non_rect: bool,
    ) {
        let options =
            &crate::MeshOptions::new(&all_is_cubes_render::camera::GraphicsOptions::default());
        let tex = crate::testing::Allocator::new();
        let opaque_block = &block::from_color!(1.0, 0.0, 0.0, 1.0);
        let maybe_transparent_block = if transparent {
            &block::from_color!(1.0, 0.0, 0.0, 0.5)
        } else {
            opaque_block
        };
        let space = Space::builder(GridAab::from_lower_size([0, 0, 0], [5, 1, 1]))
            .build_and_mutate(|m| {
                // Two blocks that need to be sorted vs. each other, if transparent
                m.set([0, 0, 0], maybe_transparent_block)?;
                m.set([2, 0, 0], maybe_transparent_block)?;
                // A third block that is opaque just to exercise having opaque indices present
                m.set([4, 0, 0], opaque_block)?;
                Ok(())
            })
            .unwrap();
        let mut block_meshes = crate::block_meshes_for_space(&space.read(), &tex, options);
        if force_non_rect {
            for mesh in &mut block_meshes {
                mesh.force_non_rect_depth_sorting();
            }
        }
        let mut space_mesh: SpaceMesh<TextureMt> =
            SpaceMesh::new(&space.read(), space.bounds(), options, &*block_meshes);

        let result = space_mesh.depth_sort_for_view(ViewpointClass::WITHIN, point3(0., 0., 0.));

        assert_ne!(
            space_mesh.opaque_range(),
            Range::from(0..0),
            "if the opaque range is empty then this test is not sufficient"
        );
        assert_eq!(
            result,
            if transparent {
                DepthSortResult {
                    // other cases might have shorter rather than equal ranges
                    changed: Some(space_mesh.transparent_range(ViewpointClass::WITHIN)),
                    info: DepthSortInfo {
                        elements_sorted: if force_non_rect {
                            // 2 transparent blocks × 6 faces × 2 triangles
                            24
                        } else {
                            // 2 transparent blocks × 6 faces × 1 square
                            12
                        },
                        groups_sorted: 1,
                        static_groups_sorted: 0,
                    },
                }
            } else {
                DepthSortResult {
                    changed: None,
                    info: DepthSortInfo {
                        elements_sorted: 0,
                        groups_sorted: 0,
                        static_groups_sorted: 0,
                    },
                }
            }
        );
    }

    /// Regression test for a bug when an index list turns out to be empty after culling.
    #[test]
    fn empty_after_culling() {
        let opaque_block = &block::from_color!(1.0, 0.0, 0.0, 1.0);
        let transparent_block = &block::from_color!(1.0, 0.0, 0.0, 0.5);
        let space = Space::builder(GridAab::from_lower_size([-1, -1, -1], [3, 3, 3]))
            .build_and_mutate(|m| {
                let center = Cube::ORIGIN;
                m.set(center, transparent_block)?;
                // Cover all but one face of the transparent block,
                // so the mesh contains only that face.
                for face in Face::ALL {
                    if face != Face::PZ {
                        m.set(center + face, opaque_block)?;
                    }
                }
                Ok(())
            })
            .unwrap();
        let (_, _, mut space_mesh) = crate::testing::mesh_blocks_and_space(&space);

        let class_with_face = ViewpointClass(vec3(Rel::Within, Rel::Within, Rel::Higher));
        let class_with_nothing = ViewpointClass(vec3(Rel::Within, Rel::Within, Rel::Lower));
        let position_with_nothing = Position::new(0.5, 0.5, 10.0);
        assert_eq!(
            (
                range_len(space_mesh.transparent_range(class_with_face)),
                range_len(space_mesh.transparent_range(class_with_nothing))
            ),
            (6, 0),
            "expected culling did not occur; test is invalid"
        );

        assert!(
            !space_mesh.needs_depth_sorting(class_with_nothing, position_with_nothing),
            "sorting should be unnecessary since the range is empty; test failed"
        );

        // this should succeed without tripping any assertions
        let result = space_mesh.depth_sort_for_view(class_with_nothing, position_with_nothing);
        assert_eq!(result.changed, None);
    }

    /// Regression test for handling the case where, after the static sort completes, there is
    /// nothing for the dynamic sort to do even though the view direction would, in the general
    /// case, require dynamic sorting.
    #[test]
    fn no_dynamic_remains_after_static() {
        let opaque_block = block::from_color!(1.0, 0.0, 0.0, 1.0);
        let transparent_block = block::from_color!(1.0, 0.0, 0.0, 0.5);
        let space = Space::builder(GridAab::from_lower_size([-1, -1, -1], [3, 3, 3]))
            .filled_with(opaque_block)
            .build_and_mutate(|m| {
                // A line of transparent blocks punching through the opaque volume.
                // Thus, only their +X and -X faces are visible.
                m.fill_uniform(
                    GridAab::from_lower_size([-1, 0, 0], [3, 1, 1]),
                    &transparent_block,
                )
            })
            .unwrap();
        let (_, _, mut space_mesh) = crate::testing::mesh_blocks_and_space(&space);

        let class = ViewpointClass(vec3(Rel::Lower, Rel::Within, Rel::Within));
        let position = Position::new(-10.5, 0.5, 0.5);
        assert_eq!(
            range_len(space_mesh.transparent_range(class)),
            6 * 3,
            "expected 3 rects",
        );
        assert_eq!(space_mesh.needs_depth_sorting(class, position), true);

        assert!(space_mesh.depth_sort_for_view(class, position).changed.is_some());
        assert_eq!(space_mesh.needs_depth_sorting(class, position), false);

        // Second sort should do nothing
        assert_eq!(
            space_mesh.depth_sort_for_view(class, position).changed,
            None
        );
    }
}
