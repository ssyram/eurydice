// Rust evaluates const functions used in statics before runtime.
const fn add_one(value: u32) -> u32 {
  value + 1
}

const fn nested(value: u32) -> u32 {
  add_one(add_one(value))
}

pub static VALUE: u32 = nested(40);

pub fn value() -> u32 {
  VALUE
}

fn main() {
  assert!(value() == 42);
}
