#[repr(transparent)]
pub struct Inner(pub u32);
#[repr(transparent)]
pub struct Outer(pub Inner);
#[repr(transparent)]
pub struct Byte(pub u8);

pub fn wrap(value: u32) -> Outer {
  unsafe { core::mem::transmute(value) }
}

pub fn unwrap(value: Outer) -> u32 {
  unsafe { core::mem::transmute(value) }
}

pub fn boolean(value: bool) -> Byte {
  unsafe { core::mem::transmute(value) }
}

fn main() {
  assert!(wrap(42).0.0 == 42);
  assert!(unwrap(wrap(17)) == 17);
  assert!(boolean(true).0 == 1);
  assert!(boolean(false).0 == 0);
}
