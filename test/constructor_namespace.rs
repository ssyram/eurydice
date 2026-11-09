// A type and its callable constructor occupy different Rust namespaces.
pub struct Wrapper(pub u32);
pub struct Generic<T>(pub T);

pub fn build(value: u32) -> Wrapper {
  let constructor: fn(u32) -> Wrapper = Wrapper;
  constructor(value)
}

pub fn generic(value: u32) -> Generic<u32> {
  let constructor: fn(u32) -> Generic<u32> = Generic;
  constructor(value)
}

// The generated constructor name must also avoid an existing user function.
pub fn Wrapper_constructor(value: u32) -> u32 {
  value + 1
}

fn main() {
  assert!(build(17).0 == 17);
  assert!(generic(23).0 == 23);
  assert!(Wrapper_constructor(4) == 5);
}
