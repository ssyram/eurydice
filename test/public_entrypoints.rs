// Public associated entrypoints must survive even without a call from Rust main.
pub struct Api;

impl Api {
  // A zero-argument public method remains callable by a generated C library client.
  pub fn answer() -> u32 {
    42
  }

  // Keep the argument and return behavior of a public non-generic method.
  pub fn next(value: u32) -> u32 {
    value + 1
  }
}

// Deliberately do not reference the methods, so pruning cannot rely on internal calls.
fn main() {}
