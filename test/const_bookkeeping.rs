const fn build(value: u32) -> u32 {
  let mut initialized = false;
  initialized = true;
  initialized = false;
  value + 1
}

pub static VALUE: u32 = build(41);

fn main() {
  assert!(VALUE == 42);
}
