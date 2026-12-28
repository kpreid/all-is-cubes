//! Fixed-point numeric types for dense vertex data storage.

use core::fmt;

use half::f16;

// -------------------------------------------------------------------------------------------------

/// Unsigned fixed-point number in 16 bits, of which 1 is a fraction bit.
///
/// Used to represent texture coordinates that may be at the edge or middle of a texel.
#[derive(Clone, Copy, Eq, PartialEq, bytemuck::Pod, bytemuck::Zeroable)]
#[repr(C)]
pub(crate) struct AbsTc(u16);

impl AbsTc {
    /// Convert floating-point to fixed-point.
    ///
    /// Panics if debug assertions are enabled and the value is out of range.
    /// Rounds if the value has unrepresentable fraction bits.
    pub(crate) fn from_float(value: f32) -> Self {
        debug_assert!(
            value >= 0.0 && value <= const { u16::MAX as f32 / 2. },
            "coordinate {value:?} out of range for fixed-point representation"
        );
        Self((value * 2.).round() as u16)
    }

    pub(crate) fn from_int(value: u16) -> Self {
        Self(value * 2)
    }

    pub(crate) fn from_int_plus_half(value: i32) -> Self {
        debug_assert!(value >= 0, "coordinate {value:?} should not be negative");
        Self((value * 2 + 1) as u16)
    }

    pub(crate) fn from_int_minus_half(value: i32) -> Self {
        debug_assert!(
            value > 0,
            "coordinate {value:?} should not be negative or zero"
        );
        Self((value * 2 - 1) as u16)
    }

    /// Packs two [`AbsTc`] into a single [`u32`] for use in vertices.
    pub(crate) fn pack(low: Self, high: Self) -> Vec2AbsTc {
        Vec2AbsTc(u32::from(low.0) | (u32::from(high.0) << 16))
    }

    /// Convert to [`f16`], rounding.
    pub fn to_f16(self) -> f16 {
        f16::from_f32(f32::from(self))
    }
}

impl From<AbsTc> for f32 {
    fn from(value: AbsTc) -> Self {
        f32::from(value.0) / 2.
    }
}

impl fmt::Debug for AbsTc {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} (fix {})", f32::from(*self), self.0)
    }
}

// -------------------------------------------------------------------------------------------------

/// Two [`AbsTc`] packed into a [`u32`], `a | (b << 16)`.
#[derive(Clone, Copy, Eq, PartialEq, bytemuck::Pod, bytemuck::Zeroable)]
#[repr(transparent)]
pub(crate) struct Vec2AbsTc(pub u32);

impl Vec2AbsTc {
    /// Reverses [`AbsTc::pack()`].
    pub(crate) fn unpack(self) -> [AbsTc; 2] {
        [AbsTc(self.0 as u16), AbsTc((self.0 >> 16) as u16)]
    }
}

impl fmt::Debug for Vec2AbsTc {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.unpack().fmt(f)
    }
}

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn abs_float_roundtrip() {
        for int_part in 0..=256u16 {
            for frac_part in 0..=1 {
                let float = f32::from(frac_part).mul_add(0.5, f32::from(int_part));
                let fix = AbsTc::from_float(float);
                assert_eq!(fix.0, int_part * 2 + frac_part);
                assert_eq!(float, f32::from(fix));
            }
        }
    }

    #[test]
    fn abs_pack_roundtrip() {
        let unpacked = [1., 1.5];
        let actual_packed = AbsTc::pack(
            AbsTc::from_float(unpacked[0]),
            AbsTc::from_float(unpacked[1]),
        );
        assert_eq!(actual_packed.unpack().map(f32::from), unpacked);
    }
}
