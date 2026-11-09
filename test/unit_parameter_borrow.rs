pub fn observe(_left: &(), _right: &()) -> u32 {
  7
}

pub fn borrowed(value: ()) -> u32 {
  observe(&value, &value)
}

fn main() {
  assert!(borrowed(()) == 7);
  let callback: fn() -> u32 = || 11;
  assert!(callback() == 11);
}
