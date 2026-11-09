pub static mut COUNTER: u32 = 0;

pub fn increment() -> u32 {
  unsafe {
    COUNTER += 1;
    COUNTER
  }
}

fn main() {
  assert!(increment() == 1);
  assert!(increment() == 2);
}
