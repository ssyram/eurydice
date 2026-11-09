// The unit field has no bytes; the union retains only the u32 member's layout.
#[repr(C)]
pub union Slot {
  pub empty: (),
  pub value: u32,
}

// Writing the unit member must not overwrite the previously stored value.
pub fn after_empty_write(value: u32) -> u32 {
  let mut slot = Slot { value };
  slot.empty = ();
  unsafe { slot.value }
}

// A fresh unit-initialized union has no initialized payload bytes to observe.
pub fn empty() -> Slot {
  Slot { empty: () }
}

// Reading the unit member does not read payload bytes.
pub fn read_empty(slot: &Slot) {
  unsafe { slot.empty }
}

// An effectful unit-valued expression must still execute exactly once.
fn mark(counter: &mut u32) {
  *counter += 1;
}

// Preserve RHS effects while omitting the zero-byte store into the union.
pub fn with_effect(value: u32, counter: &mut u32) -> u32 {
  let mut slot = Slot { value };
  slot.empty = mark(counter);
  unsafe { slot.value }
}

// Check no-op writes, fresh construction, unit reads and one RHS side effect.
fn main() {
  assert!(after_empty_write(0x12345678) == 0x12345678);
  read_empty(&empty());
  let mut counter = 0;
  assert!(with_effect(0x12345678, &mut counter) == 0x12345678);
  assert!(counter == 1);
}
