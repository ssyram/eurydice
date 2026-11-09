pub struct Inner {
  pub first: u32,
  pub second: u32,
}

pub struct Outer {
  pub value: Inner,
  pub ready: bool,
}

const fn inner() -> Inner {
  Inner { first: 3, second: 7 }
}

const fn outer() -> Outer {
  let value = inner();
  Outer { value, ready: true }
}

pub static VALUE: Outer = outer();
pub static REFERENCED: &Inner = &Inner { first: 5, second: 9 };

fn main() {
  assert!(VALUE.value.first == 3);
  assert!(VALUE.value.second == 7);
  assert!(VALUE.ready);
  assert!(REFERENCED.first == 5);
  assert!(REFERENCED.second == 9);
}
