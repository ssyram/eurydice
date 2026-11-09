pub struct Pair {
  pub value: u32,
}

pub static BASE: u32 = 41;
pub const VALUES: [Pair; 1] = [Pair { value: BASE }];

pub fn values() -> &'static [Pair; 1] {
  &VALUES
}

fn main() {
  assert!(values()[0].value == 41);
}
