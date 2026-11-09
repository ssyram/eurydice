#![feature(core_intrinsics)]

pub fn bytes(value: u16) -> [u8; 2] {
  unsafe { core::mem::transmute(value) }
}

pub fn integer(value: [u8; 2]) -> u16 {
  unsafe { core::mem::transmute(value) }
}

pub fn swapped(value: u64) -> u64 {
  core::intrinsics::bswap(value)
}

fn main() {
  let representation = bytes(0x1234);
  assert!(integer(representation) == 0x1234);
  #[cfg(target_endian = "little")]
  {
    assert!(representation[0] == 0x34);
    assert!(representation[1] == 0x12);
  }
  #[cfg(target_endian = "big")]
  {
    assert!(representation[0] == 0x12);
    assert!(representation[1] == 0x34);
  }
  assert!(swapped(0x0123456789abcdef) == 0xefcdab8967452301);
  assert!(swapped(0) == 0);
  assert!(swapped(0xffffffffffffffff) == 0xffffffffffffffff);
}
