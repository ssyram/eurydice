#![feature(core_intrinsics)]

// Saturate pointer-sized sums at the target's unsigned maximum.
pub fn add_size(lhs: usize, rhs: usize) -> usize {
  core::intrinsics::saturating_add(lhs, rhs)
}

// Narrow operands still need a wrapped sum before testing the carry.
pub fn add_byte(lhs: u8, rhs: u8) -> u8 {
  core::intrinsics::saturating_add(lhs, rhs)
}

// The widest supported addition must not require a wider integer type.
pub fn add_wide(lhs: u64, rhs: u64) -> u64 {
  core::intrinsics::saturating_add(lhs, rhs)
}

// Branch hints affect optimization, not their boolean value or argument effects.
pub fn hinted(value: bool) -> bool {
  core::intrinsics::unlikely(core::intrinsics::likely(value))
}

// Check normal and overflowing sums and both possible branch-hint values.
fn main() {
  assert!(add_size(20, 22) == 42);
  assert!(add_size(!0usize, 1) == !0usize);
  assert!(add_size(!0usize, !0usize) == !0usize);
  assert!(add_byte(200, 55) == 255);
  assert!(add_byte(200, 56) == 255);
  assert!(add_wide(0xffffffffffffffff, 1) == 0xffffffffffffffff);
  assert!(add_wide(0xffffffffffffffff, 0xffffffffffffffff) == 0xffffffffffffffff);
  assert!(hinted(true));
  assert!(!hinted(false));
}
