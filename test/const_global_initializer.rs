// Reading an immutable Rust static in another initializer is evaluated at compile time.
pub static BASE: u32 = 41;
pub static VALUE: u32 = BASE + 1;
pub static REFERENCE: &u32 = &BASE;

pub struct Pair {
  pub value: u32,
}

pub static BORROW: &Pair = &Pair { value: BASE };

pub fn base() -> &'static u32 {
  &BASE
}

pub fn value() -> u32 {
  VALUE
}

pub fn reference() -> &'static u32 {
  REFERENCE
}

fn main() {
  assert!(*base() == 41);
  assert!(*reference() == 41);
  assert!(value() == 42);
  assert!(BORROW.value == 41);
}
