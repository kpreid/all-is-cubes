#![feature(const_clone)]
#![feature(const_default)]
#![feature(const_convert)]
#![feature(const_index)]
#![feature(const_trait_impl)]
#![feature(doc_cfg)]
#![feature(fmt_debug)]
#![feature(get_set_bit)]
#![feature(impl_restriction)]
#![feature(large_assignments)]
#![move_size_limit = "256"]
#![feature(macro_attr)]
#![feature(mut_restriction)]
#![feature(new_range)]
#![feature(register_tool)]
#![feature(try_blocks)]

//! This library is an internal component of [`all-is-cubes`],
//! which defines some core mathematical types and functions.
//! Do not depend on this library; use only [`all-is-cubes`] instead.
//!
//! [`all-is-cubes`]: https://crates.io/crates/all-is-cubes/

#![no_std]
#![register_tool(mutants)]
// Crate-specific lint settings. (General settings can be found in the workspace manifest.)
#![cfg_attr(
    not(any(test, feature = "arbitrary")),
    warn(clippy::std_instead_of_core, clippy::std_instead_of_alloc)
)]
#![cfg_attr(not(feature = "std"), allow(clippy::arc_with_non_send_sync))]
#![warn(clippy::missing_inline_in_public_items)]
#![cfg_attr(test, allow(dead_code_pub_in_binary, reason = "FP on test binaries"))]

extern crate alloc;
#[cfg(any(feature = "std", test))]
extern crate std;

/// Do not use this module directly; its contents are re-exported from `all-is-cubes`.
pub mod math;

/// Do not use this module directly; its contents are re-exported from `all-is-cubes`.
pub mod raycast;

/// Do not use this module directly; its contents are re-exported from `all-is-cubes`.
pub mod resolution;

/// Do not use this module directly; its contents are re-exported from `all-is-cubes`.
pub mod time;

/// Do not use this module directly; its contents are re-exported from `all-is-cubes`.
pub mod util;

// reexport for convenience of our tests
#[doc(hidden)]
pub use euclid;
