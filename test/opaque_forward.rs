#![feature(extern_types)]

// A foreign type has no Rust layout; its pointer requires a C forward declaration.
unsafe extern "C" {
  pub type Token;
}

pub fn identity(value: *const Token) -> *const Token {
  value
}

fn main() {}
