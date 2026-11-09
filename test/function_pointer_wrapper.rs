#[repr(transparent)]
pub struct Callback(pub fn() -> u32);

pub fn wrap(callback: fn() -> u32) -> Callback {
  Callback(callback)
}

pub struct Generic<T>(pub T);

pub fn generic(callback: fn() -> u32) -> Generic<fn() -> u32> {
  Generic(callback)
}

fn seven() -> u32 {
  7
}

fn main() {
  let callback = wrap(seven);
  assert!(callback.0() == 7);
  let callback = generic(seven);
  assert!(callback.0() == 7);
}
