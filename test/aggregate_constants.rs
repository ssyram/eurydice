// Aggregate constants retain static storage when borrowed and value semantics when copied.
pub struct Record {
  numbers: [u32; 3],
  flag: bool,
}

pub const RECORD: Record = Record { numbers: [3, 5, 8], flag: true };
pub const MATRIX: [[u16; 2]; 2] = [[1, 2], [3, 4]];

pub fn record() -> &'static Record {
  &RECORD
}

pub fn matrix() -> [[u16; 2]; 2] {
  MATRIX
}

fn main() {
  let reference = record();
  assert!(reference.numbers[0] == 3);
  assert!(reference.numbers[1] == 5);
  assert!(reference.numbers[2] == 8);
  assert!(reference.flag);
  let mut copy = matrix();
  copy[0][1] = 9;
  assert!(copy[0][1] == 9);
  assert!(matrix()[0][1] == 2);
  assert!(matrix()[1][1] == 4);
}

