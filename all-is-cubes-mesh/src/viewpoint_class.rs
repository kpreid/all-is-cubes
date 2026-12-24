use core::fmt;

use exhaust::Exhaust;

use all_is_cubes::euclid::{self, Vector3D, vec3};
use all_is_cubes::math::lines::Wireframe as _;
use all_is_cubes::math::{Axis, Cube, Face, FreePoint, GridRotation, lines};

use crate::Aabb;
#[cfg(doc)]
use crate::{MeshMeta, SpaceMesh};

// -------------------------------------------------------------------------------------------------

/// Classification of the relationship of a viewpoint to the bounding box of a viewed object.
///
/// Each value of this type identifies an ordering for depth sorting, and a filter for culling,
/// the triangles of a [`SpaceMesh`] based on the direction from which the mesh is being viewed.
///
/// Concretely, there are currently 27 classes, each corresponding to one of the possible
/// ordering relationships between the coordinates of a point and the faces of an
/// axis-aligned bounding box. However, that may change in the future.
///
/// Create this using [`ViewpointClass::from_view_of_aabb()`],
/// then use it in [`MeshMeta::transparent_range()`].
#[derive(Copy, Clone, Eq, Hash, PartialEq)]
pub struct ViewpointClass(
    /// Specifies the relationship which the viewpoint has to the viewed mesh’s bounding box,
    /// per axis.
    ///
    /// TODO: stop needing this to be public for decoupling
    pub(crate) Vector3D<Rel, ()>,
);

/// Relationship of the viewpoint to the mesh on one axis.
#[derive(Clone, Copy, Eq, Hash, PartialEq, exhaust::Exhaust)]
#[exhaust(factory_is_self)]
#[doc(hidden)] // public-in-private just for convenience in the `Exhaust` implementation.
#[allow(unnameable_types)]
pub enum Rel {
    /// The viewpoint is lower on this axis than the bounding box.
    Lower = 0,
    /// The viewpoint is within the bounding box on this axis.
    Within = 1,
    /// The viewpoint is higher on this axis than the bounding box.
    Higher = 2,
}

impl ViewpointClass {
    /// Unspecified ordering and no culling.
    ///
    /// Use this when you need to read the mesh’s indices without regard for view direction,
    /// such as to prepare an unsorted, unculled export.
    //---
    // Note: The use of `WITHIN` is because we omit known back-faces from the other options,
    // whereas `WITHIN` always has to be complete — well, except that it could omit faces that are
    // _on_ the bounding box which cannot be seen from within, but that is not currently
    // implemented. If we did implement that culling, we would need to define a separate value for
    // this purpose, but that is unlikely to be worthwhile.
    //
    // The superfluous `const` block nudges rustdoc into not showing the value.
    pub const ALL_UNSORTED: Self = const { Self::WITHIN };

    /// The viewpoint is within the volume.
    pub(crate) const WITHIN: Self = Self(vec3(Rel::Within, Rel::Within, Rel::Within));

    /// Number of distinct [`Self`] values; one plus the maximum of [`Self::to_index()`].
    pub(crate) const COUNT: usize = 3_usize.pow(3);

    /// Maps `self` to a unique integer.
    pub(crate) fn to_index(self) -> usize {
        let [x, y, z] = self.0.into();

        // This is the same ordering as `exhaust()` gives,
        // which matters for debug formatting elsewhere but not for functionality.
        (x as usize * 3 + y as usize) * 3 + z as usize
    }

    /// Calculates the [`ViewpointClass`] value suitable for `camera_position` viewing a mesh with
    /// bounds `geometry_bounds`.
    ///
    /// The coordinate system used for the provided point and bounding box does not matter as
    /// long as they use the same one.
    ///
    /// If `geometry_bounds` is [empty][euclid::Box3D::is_empty], then returns an arbitrary value.
    pub fn from_view_of_aabb<U>(
        camera_position: euclid::Point3D<f64, U>,
        geometry_bounds: impl Into<euclid::Box3D<f64, U>>,
    ) -> Self {
        fn inner(
            camera_position: euclid::Point3D<f64, euclid::UnknownUnit>,
            geometry_bounds: euclid::Box3D<f64, euclid::UnknownUnit>,
        ) -> ViewpointClass {
            let mut ord = ViewpointClass::WITHIN;
            for axis in Axis::ALL {
                if camera_position[axis] < geometry_bounds.min[axis] {
                    ord.0[axis] = Rel::Lower
                } else if camera_position[axis] > geometry_bounds.max[axis] {
                    ord.0[axis] = Rel::Higher
                }
            }

            ord
        }

        inner(
            camera_position.to_untyped(),
            geometry_bounds.into().to_untyped(),
        )
    }

    /// Like [`ViewpointClass::from_view_of_aabb()`], but simplified for unit cubes.
    pub fn from_view_of_cube(view_point: FreePoint, cube: Cube) -> Self {
        let relative_view_point = view_point - cube.lower_bounds().to_f64();
        let mut ord = ViewpointClass::WITHIN;
        for axis in Axis::ALL {
            if relative_view_point[axis] < 0.0 {
                ord.0[axis] = Rel::Lower
            } else if relative_view_point[axis] > 1.0 {
                ord.0[axis] = Rel::Higher
            }
        }

        ord
    }

    /// Inverse of [`ViewpointClass::from_view_of_aabb()`]; returns the box containing all points
    /// which would produce this class if passed as the `camera_position` to
    /// [`ViewpointClass::from_view_of_aabb()`].
    ///
    /// Exception:
    /// If `geometry_bounds` [is empty][Aabb::EMPTY], then returns [`Aabb::EVERYWHERE`].
    /// This lacks the consistency property, but is overall simpler and agrees with the
    /// behavior of [`TransparentMeta::depth_sort_validity`].
    pub(crate) fn region_of_applicability(self, geometry_bounds: Aabb) -> Aabb {
        if geometry_bounds.is_empty() {
            return Aabb::EVERYWHERE;
        }
        let geometry_bounds = euclid::Box3D::from(geometry_bounds);
        use crate::aabb::{NN_INF, NN_NEG_INF};
        let mut region = Aabb::EVERYWHERE;
        for axis in Axis::ALL {
            match self.0[axis] {
                Rel::Lower => region.set_axis_range(axis, NN_NEG_INF, geometry_bounds.min[axis]),
                Rel::Higher => region.set_axis_range(axis, geometry_bounds.max[axis], NN_INF),
                Rel::Within => region.set_axis_range(
                    axis,
                    geometry_bounds.min[axis],
                    geometry_bounds.max[axis],
                ),
            }
        }
        region
    }

    /// Counts how many axes have the viewpoint within the bounding box when projected on that axis.
    pub(crate) fn within_on_axes(self) -> u8 {
        let Self(Vector3D { x, y, z, .. }) = self;
        u8::from(x == Rel::Within) + u8::from(y == Rel::Within) + u8::from(z == Rel::Within)
    }

    /// Returns a rotation which rotates vertex positions into positions whose lexicographic
    /// ordering is this class’s ordering.
    pub(crate) fn sort_key_rotation(self) -> GridRotation {
        // Find the axis permutation that puts the `Within` axes last,
        // to support the partly-static sorting of partly-`Within` classes.
        //
        // (This is defined as the inverse permutation because the way `GridRotation` names work
        // makes it easier to read that way.)
        let inverse_permutation = if self.0.x == Rel::Within {
            if self.0.y == Rel::Within {
                GridRotation::RZYX
            } else {
                // either X and Z are Within, or only X is
                GridRotation::RYZX
            }
        } else if self.0.y == Rel::Within {
            // Y is Within and X is not
            GridRotation::RXZY
        } else {
            // either only Z is Within or nothing is
            GridRotation::RXYZ
        };

        // Find which axes need to be negated to get a nonnegative result.
        let flips = if self.0.x == Rel::Lower {
            GridRotation::RxYZ
        } else {
            GridRotation::IDENTITY
        } * if self.0.y == Rel::Lower {
            GridRotation::RXyZ
        } else {
            GridRotation::IDENTITY
        } * if self.0.z == Rel::Lower {
            GridRotation::RXYz
        } else {
            GridRotation::IDENTITY
        };

        // Compose the transformations.
        inverse_permutation.inverse() * flips
    }

    /// Returns whether a triangle with the given orientation may be visible from this viewpoint.
    ///
    /// For example, if this viewpoint is outside of the box in the negative X direction, then any
    /// [`Face::PX`] cannot possibly be visible.
    pub(crate) fn face_visible_from_here(self, face: Face) -> bool {
        self.0[face.axis()]
            != if face.is_negative() {
                Rel::Higher
            } else {
                Rel::Lower
            }
    }

    /// Draw a ray pointing towards the applicable corner, edge, or face of `bb`.
    #[cfg_attr(not(feature = "dynamic"), expect(dead_code))]
    pub(crate) fn debug_lines(self, bb: Aabb, output: &mut impl Extend<[lines::Vertex; 2]>) {
        if self == Self::WITHIN {
            // TODO: draw a marker for this case
            return;
        }

        let bb = euclid::Box3D::from(bb);
        let direction = self
            .0
            .map(|rel| match rel {
                Rel::Lower => 1.,
                Rel::Within => 0.,
                Rel::Higher => -1.,
            })
            .cast_unit::<Cube>()
            .normalize()
            * 5.0;
        let mut corner = euclid::Point3D::zero();
        for axis in Axis::ALL {
            corner[axis] = match self.0[axis] {
                Rel::Lower => bb.min[axis],
                Rel::Within => bb.center()[axis],
                Rel::Higher => bb.max[axis],
            }
        }
        all_is_cubes::raycast::Ray {
            origin: (corner - direction).to_f64(),
            direction: direction.to_f64().cast_unit(),
        }
        .wireframe_points(output);
    }
}

// This explicit impl is needed because Vector3D doesn't implement Exhaust
impl Exhaust for ViewpointClass {
    type Iter = <[Rel; 3] as Exhaust>::Iter;
    type Factory = <[Rel; 3] as Exhaust>::Factory;

    fn exhaust_factories() -> Self::Iter {
        <[Rel; 3]>::exhaust_factories()
    }

    fn from_factory(factory: Self::Factory) -> Self {
        Self(factory.map(Rel::from_factory).into())
    }
}

impl fmt::Debug for ViewpointClass {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for axis in Axis::ALL {
            self.0[axis].fmt(f)?;
        }
        Ok(())
    }
}

impl fmt::Debug for Rel {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.pad(match self {
            Rel::Lower => "−", // U+2212 MINUS SIGN for best symmetry
            Rel::Within => "W",
            Rel::Higher => "+",
        })
    }
}

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use all_is_cubes::euclid::{Point3D, point3};
    use all_is_cubes::math::Aab;
    use alloc::format;
    use alloc::vec::Vec;
    use core::range::Range;
    use std::println;

    #[test]
    fn debug() {
        assert_eq!(
            format!(
                "{:?}",
                ViewpointClass(vec3(Rel::Lower, Rel::Within, Rel::Higher))
            ),
            "−W+"
        );
    }

    #[test]
    fn class_region_consistency() {
        let geometry_bounds = Aabb::from_iter([point3(1., 2., 3.), point3(4., 5., 6.)]);
        for test_point in itertools::iproduct!(
            // far below, zero, lower boundary, within the box, upper boundary, a position far above.
            [-100.0, 0.0, 1.0, 2.0, 4.0, 100.0],
            [-100.0, 0.0, 2.0, 3.0, 5.0, 100.0],
            [-100.0, 0.0, 3.0, 4.0, 6.0, 100.0],
        ) {
            let test_point = Point3D::<f32, _>::from(test_point);
            let class = ViewpointClass::from_view_of_aabb(test_point.to_f64(), geometry_bounds);
            assert!(class.region_of_applicability(geometry_bounds).contains(test_point));
        }
    }

    #[test]
    fn class_choice_when_geometry_bounds_is_empty() {
        // We're testing the behavior with this box.
        let geometry_bounds = Aabb::EMPTY;

        // This should not panic, but we don’t care what choice it makes.
        _ = ViewpointClass::from_view_of_aabb(point3(1., 2., 3.), geometry_bounds);

        // region_of_applicability() is documented to always return EVERYWHERE
        for other_class in ViewpointClass::exhaust() {
            assert_eq!(
                other_class.region_of_applicability(geometry_bounds),
                Aabb::EVERYWHERE
            );
        }
    }

    /// Generic tests for all cases can be confusing and themselves incorrect.
    /// Let's exercise some boring cases “end to end” with explanation.
    #[test]
    fn concrete_test_1() {
        // Suppose that the camera is located in the +X+Y+Z octant relative to the geometry.
        let class = ViewpointClass::from_view_of_aabb(point3(1., 1., 1.), Aab::ZERO);

        // `Rel` names refer to the position of the camera relative to the geometry.
        // Here, the camera is higher.
        assert_eq!(class, ViewpointClass(Vector3D::splat(Rel::Higher)));

        // In this case, the sorting rotation can be the identity rotation, because the
        // drawing order is the ordering where coordinates increase.
        assert_eq!(class.sort_key_rotation(), GridRotation::IDENTITY);

        // TODO: run an actual depth sorting function and confirm it agrees with this.
    }

    /// As [`concrete_test_1`] but with a non-identity transform.
    #[test]
    fn concrete_test_2() {
        // Suppose that the camera is located in the +X-Y-Z octant relative to the geometry.
        let class = ViewpointClass::from_view_of_aabb(point3(-1., 1., 1.), Aab::ZERO);

        assert_eq!(
            class,
            ViewpointClass(vec3(Rel::Lower, Rel::Higher, Rel::Higher))
        );

        // The sorting rotation flips the X axis so that drawing order is the order where
        // the X axis decreases.
        assert_eq!(class.sort_key_rotation(), GridRotation::RxYZ);
    }

    #[test]
    fn list_of_classes_is_complete() {
        assert_eq!(ViewpointClass::exhaust().count(), ViewpointClass::COUNT);
    }

    // TODO: This test was originally from an older design of `ViewpointClass`.
    // It exercises more cases than needed and I don’t know if it has complete coverage any more.
    #[test]
    fn from_view_of_aabb() {
        let mut problems = Vec::new();
        // A coordinate range of ±3 will (more than) exercise every combination of axis orderings.
        let range = Range::from(-3..3);
        // TODO: exercise the bounds not being near 0
        let bounds = Aab::from_lower_upper([-0.5, -0.5, -0.5], [0.5, 0.5, 0.5]);
        for x in range {
            for y in range {
                for z in range {
                    let camera_position = point3(x, y, z);

                    let class = ViewpointClass::from_view_of_aabb(camera_position.to_f64(), bounds);

                    // TODO: this added assertion doesn't fit well in this test
                    for axis in Axis::ALL {
                        if camera_position[axis] == 0 {
                            assert_eq!(class.0[axis], Rel::Within);
                        }
                    }

                    let rotated_position =
                        class.sort_key_rotation().transform_vector(camera_position.to_vector());
                    // The sort rotation is supposed to rotate vertex positions so that they
                    // are back-to-front as coordinates increase.
                    // Therefore, if we rotate the vector which is the direction
                    // pointing towards the camera, it is now a vector pointing towards
                    // more positive coordinates, i.e. its components are non-negative.
                    let good = rotated_position.x >= 0
                        && rotated_position.y >= 0
                        && rotated_position.z >= 0;
                    println!(
                        "{:?} → {:?} → {:?}{}",
                        camera_position,
                        class,
                        rotated_position,
                        if good { "" } else { " (wrong)" }
                    );
                    if !good {
                        // Defer assertions to end so we can report all cases before panicking.
                        problems.push(rotated_position);
                    }
                }
            }
        }
        assert_eq!(problems, []);
    }
}
