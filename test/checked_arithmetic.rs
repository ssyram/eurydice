#![feature(core_intrinsics)]

// Return the wrapped i32 product and its overflow flag, not a panicking product.
pub fn multiply(lhs: i32, rhs: i32) -> (i32, bool) {
  core::intrinsics::mul_with_overflow(lhs, rhs)
}

// Return the wrapped signed sum and its overflow flag.
pub fn add(lhs: i32, rhs: i32) -> (i32, bool) {
  core::intrinsics::add_with_overflow(lhs, rhs)
}

// Return the wrapped signed difference and its overflow flag.
pub fn subtract(lhs: i32, rhs: i32) -> (i32, bool) {
  core::intrinsics::sub_with_overflow(lhs, rhs)
}

// Exercise unsigned multiplication at the widest supported input width.
pub fn unsigned(lhs: u32, rhs: u32) -> (u32, bool) {
  core::intrinsics::mul_with_overflow(lhs, rhs)
}

// A u16 product must not overflow a promoted signed C int before narrowing.
pub fn small(lhs: u16, rhs: u16) -> (u16, bool) {
  core::intrinsics::mul_with_overflow(lhs, rhs)
}

// Exercise unsigned underflow and byte-width narrowing.
pub fn subtract_byte(lhs: u8, rhs: u8) -> (u8, bool) {
  core::intrinsics::sub_with_overflow(lhs, rhs)
}

// Check ordinary results, overflow boundaries and the signed minimum/-1 case.
fn main() {
  let (value, overflow) = multiply(3, 7);
  assert!(value == 21 && !overflow);
  let (value, overflow) = multiply(2147483647, 2);
  assert!(value == -2 && overflow);
  let (value, overflow) = multiply(-2147483648, -1);
  assert!(value == -2147483648 && overflow);
  let (value, overflow) = multiply(2147483647, 2147483647);
  assert!(value == 1 && overflow);
  let (value, overflow) = multiply(-2147483648, 0);
  assert!(value == 0 && !overflow);
  let (value, overflow) = add(2147483647, 1);
  assert!(value == -2147483648 && overflow);
  let (value, overflow) = add(20, 22);
  assert!(value == 42 && !overflow);
  let (value, overflow) = subtract(-2147483648, 1);
  assert!(value == 2147483647 && overflow);
  let (value, overflow) = subtract(20, 22);
  assert!(value == -2 && !overflow);
  let (value, overflow) = unsigned(4294967295, 4294967295);
  assert!(value == 1 && overflow);
  let (value, overflow) = unsigned(0, 4294967295);
  assert!(value == 0 && !overflow);
  let (value, overflow) = small(65535, 65535);
  assert!(value == 1 && overflow);
  let (value, overflow) = small(200, 300);
  assert!(value == 60000 && !overflow);
  let (value, overflow) = subtract_byte(0, 1);
  assert!(value == 255 && overflow);
  let (value, overflow) = subtract_byte(255, 255);
  assert!(value == 0 && !overflow);
}
