#pragma once

#include <inttypes.h>
#include <stdalign.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _MSC_VER
// For __popcnt
#include <intrin.h>
#endif

#include "krml/internal/target.h"
#include "krml/lowstar_endianness.h"

/* Rust's x86 SSE2 integer vector has the native compiler vector ABI. Keep loads
   unaligned and use intrinsic byte ordering for the sign-bit mask. */
#if defined(__SSE2__) || defined(_M_X64) ||                                    \
    (defined(_M_IX86_FP) && _M_IX86_FP >= 2)
#include <emmintrin.h>
typedef __m128i Eurydice_m128i;

static inline Eurydice_m128i
Eurydice_sse2_loadu_si128(const Eurydice_m128i *pointer) {
  return _mm_loadu_si128(pointer);
}

static inline Eurydice_m128i Eurydice_sse2_or_si128(Eurydice_m128i left,
                                                    Eurydice_m128i right) {
  return _mm_or_si128(left, right);
}

static inline int32_t Eurydice_sse2_movemask_epi8(Eurydice_m128i value) {
  return _mm_movemask_epi8(value);
}
#endif

/* Keep atomic memory orders distinct from Rust enum discriminants. GCC/Clang
   builtins operate on the original scalar address, without a non-atomic load.
   Volatile variants add the qualifier to the whole pointee, including pointers.
 */
#define Eurydice_atomic_load_relaxed(source, T, _)                             \
  __atomic_load_n((source), __ATOMIC_RELAXED)
#define Eurydice_atomic_load_acquire(source, T, _)                             \
  __atomic_load_n((source), __ATOMIC_ACQUIRE)
#define Eurydice_atomic_load_seqcst(source, T, _)                              \
  __atomic_load_n((source), __ATOMIC_SEQ_CST)
#define Eurydice_atomic_load_relaxed_volatile(source, T, _)                    \
  __atomic_load_n((const volatile __typeof__(*(source)) *)(source),            \
                  __ATOMIC_RELAXED)
#define Eurydice_atomic_load_acquire_volatile(source, T, _)                    \
  __atomic_load_n((const volatile __typeof__(*(source)) *)(source),            \
                  __ATOMIC_ACQUIRE)
#define Eurydice_atomic_load_seqcst_volatile(source, T, _)                     \
  __atomic_load_n((const volatile __typeof__(*(source)) *)(source),            \
                  __ATOMIC_SEQ_CST)

/* Atomic stores preserve Rust memory ordering, not just scalar assignment.
 * A volatile pointer store qualifies the pointer object, not its pointee. */
#define Eurydice_atomic_store_relaxed(destination, value, T, _)                \
  __atomic_store_n((destination), (value), __ATOMIC_RELAXED)
#define Eurydice_atomic_store_release(destination, value, T, _)                \
  __atomic_store_n((destination), (value), __ATOMIC_RELEASE)
#define Eurydice_atomic_store_seqcst(destination, value, T, _)                 \
  __atomic_store_n((destination), (value), __ATOMIC_SEQ_CST)
#define Eurydice_atomic_store_relaxed_volatile(destination, value, T, _)       \
  __atomic_store_n((volatile __typeof__(*(destination)) *)(destination),       \
                   (value), __ATOMIC_RELAXED)
#define Eurydice_atomic_store_release_volatile(destination, value, T, _)       \
  __atomic_store_n((volatile __typeof__(*(destination)) *)(destination),       \
                   (value), __ATOMIC_RELEASE)
#define Eurydice_atomic_store_seqcst_volatile(destination, value, T, _)        \
  __atomic_store_n((volatile __typeof__(*(destination)) *)(destination),       \
                   (value), __ATOMIC_SEQ_CST)

/* Native read-modify-write operations, with compile-time memory orders. */
#define Eurydice_atomic_exchange_relaxed(destination, value, T, _)             \
  __atomic_exchange_n((destination), (value), __ATOMIC_RELAXED)
#define Eurydice_atomic_exchange_acquire(destination, value, T, _)             \
  __atomic_exchange_n((destination), (value), __ATOMIC_ACQUIRE)
#define Eurydice_atomic_exchange_release(destination, value, T, _)             \
  __atomic_exchange_n((destination), (value), __ATOMIC_RELEASE)
#define Eurydice_atomic_exchange_acqrel(destination, value, T, _)              \
  __atomic_exchange_n((destination), (value), __ATOMIC_ACQ_REL)
#define Eurydice_atomic_exchange_seqcst(destination, value, T, _)              \
  __atomic_exchange_n((destination), (value), __ATOMIC_SEQ_CST)
#define Eurydice_atomic_compare_exchange_strong_relaxed_relaxed(               \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_RELAXED, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_strong_acquire_relaxed(               \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_strong_acquire_acquire(               \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_ACQUIRE, __ATOMIC_ACQUIRE)
#define Eurydice_atomic_compare_exchange_strong_release_relaxed(               \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_RELEASE, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_strong_acqrel_relaxed(                \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_strong_acqrel_acquire(                \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)
#define Eurydice_atomic_compare_exchange_strong_seqcst_relaxed(                \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_SEQ_CST, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_strong_seqcst_acquire(                \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_SEQ_CST, __ATOMIC_ACQUIRE)
#define Eurydice_atomic_compare_exchange_strong_seqcst_seqcst(                 \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), false,     \
                              __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)
#define Eurydice_atomic_compare_exchange_weak_relaxed_relaxed(                 \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_RELAXED, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_weak_acquire_relaxed(                 \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_ACQUIRE, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_weak_acquire_acquire(                 \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_ACQUIRE, __ATOMIC_ACQUIRE)
#define Eurydice_atomic_compare_exchange_weak_release_relaxed(                 \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_RELEASE, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_weak_acqrel_relaxed(                  \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_weak_acqrel_acquire(                  \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)
#define Eurydice_atomic_compare_exchange_weak_seqcst_relaxed(                  \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_SEQ_CST, __ATOMIC_RELAXED)
#define Eurydice_atomic_compare_exchange_weak_seqcst_acquire(                  \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_SEQ_CST, __ATOMIC_ACQUIRE)
#define Eurydice_atomic_compare_exchange_weak_seqcst_seqcst(                   \
    destination, expected, desired, T, _)                                      \
  __atomic_compare_exchange_n((destination), (expected), (desired), true,      \
                              __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST)

// C++ HELPERS

#if defined(__cplusplus)

#ifndef KRML_HOST_EPRINTF
#define KRML_HOST_EPRINTF(...) fprintf(stderr, __VA_ARGS__)
#endif

#include <utility>

#ifndef __cpp_lib_type_identity
template <class T> struct type_identity {
  using type = T;
};

template <class T> using type_identity_t = typename type_identity<T>::type;
#else
using std::type_identity_t;
#endif

#define KRML_UNION_CONSTRUCTOR(T)                                              \
  template <typename V>                                                        \
  constexpr T(int t, V U::*m, type_identity_t<V> v) : tag(t) {                 \
    val.*m = std::move(v);                                                     \
  }                                                                            \
  T() = default;

#endif

// GENERAL-PURPOSE STUFF

#define LowStar_Ignore_ignore(e, t, _ret_t) ((void)e)

#define EURYDICE_ASSERT(test, msg)                                             \
  do {                                                                         \
    if (!(test)) {                                                             \
      fprintf(stderr, "assertion \"%s\" failed: file \"%s\", line %d\n", msg,  \
              __FILE__, __LINE__);                                             \
      exit(255);                                                               \
    }                                                                          \
  } while (0)

// POINTER BYTE OFFSETS

/* Function pointers may be converted to another function-pointer type for
   comparison and back, but must not be called at an incompatible signature. */
typedef void (*Eurydice_erased_function_pointer)(void);
static inline bool
Eurydice_function_pointer_equal(Eurydice_erased_function_pointer left,
                                Eurydice_erased_function_pointer right) {
  return left == right;
}

/* Add a signed byte offset under Rust's in-bounds precondition. A zero offset
   preserves the original pointer, including null and zero-sized addresses. */
static inline const void *Eurydice_pointer_offset_const(const void *base,
                                                        ptrdiff_t bytes) {
  if (bytes == 0)
    return base;
  return (const uint8_t *)base + bytes;
}

/* Mutable counterpart of the byte-offset helper; the input grants write access.
 */
static inline void *Eurydice_pointer_offset_mut(void *base, ptrdiff_t bytes) {
  return (void *)Eurydice_pointer_offset_const(base, bytes);
}

// BYTE COMPARISON

/* Unlike in-bounds offsets, wrapping offsets may leave an allocation and later
   return to it. Unsigned address arithmetic avoids invalid C pointer additions
   and signed overflow; zero-sized Rust elements preserve the original pointer.
 */
static inline const void *
Eurydice_wrapping_pointer_offset(const void *base, ptrdiff_t count,
                                 size_t element_size) {
  if (count == 0 || element_size == 0)
    return base;
  return (const void *)((uintptr_t)base +
                        (uintptr_t)count * (uintptr_t)element_size);
}

/* Rust compare_bytes observes unsigned bytes and specifies only the result's
   sign. Avoid calling memcmp for an empty region; each argument is still
   evaluated once by the ordinary function call. */
static inline int32_t Eurydice_compare_bytes(const uint8_t *left,
                                             const uint8_t *right,
                                             size_t count) {
  return count == 0 ? 0 : (int32_t)memcmp(left, right, count);
}

// POINTER DISTANCE

/* Rust requires a nonzero element size and a same-allocation byte difference
   fitting ptrdiff_t, unless both pointers are equal. Handle equality before
   subtraction so identical null or dangling pointers also have distance zero.
 */
static inline ptrdiff_t Eurydice_pointer_distance(const uint8_t *left,
                                                  const uint8_t *right,
                                                  size_t element_size) {
  return left == right ? 0 : (left - right) / (ptrdiff_t)element_size;
}

// BIT COUNTS

/* Native C has concrete pointer addresses, not Miri's symbolic alignments.
   Validate the promise instead of supplying an unresolved interpreter hook or
   silently ignoring its operands. Zero is never a valid requested alignment.
 */
static inline void Eurydice_promise_alignment(const void *pointer,
                                              size_t alignment) {
  EURYDICE_ASSERT(alignment != 0 && (alignment & (alignment - 1)) == 0 &&
                      ((uintptr_t)pointer & (alignment - 1)) == 0,
                  "invalid pointer alignment promise");
}

/* Preserve the original integer width for zero inputs. The nonzero intrinsic
   uses the same computation on its valid domain, where bits must not be zero.
 */
static inline uint32_t Eurydice_trailing_zeros64(uint64_t bits,
                                                 uint32_t source_width) {
  if (bits == 0)
    return source_width;
#if defined(__GNUC__) || defined(__clang__)
  return (uint32_t)__builtin_ctzll(bits);
#else
  uint32_t count = 0;
  while ((bits & UINT64_C(1)) == 0) {
    ++count;
    bits >>= 1;
  }
  return count;
#endif
}

/* The input was zero-extended from source_width (1..64). Runtime arguments are
   evaluated once; never call a native clz primitive with a zero operand. */
static inline uint32_t Eurydice_leading_zeros64_impl(uint64_t bits,
                                                     uint32_t source_width) {
  if (bits == 0)
    return source_width;
  uint32_t count = 0;
  uint64_t mask = UINT64_C(1) << (source_width - 1);
  while ((bits & mask) == 0) {
    ++count;
    mask >>= 1;
  }
  return count;
}

#if defined(__GNUC__) || defined(__clang__)
/* The constant branch supports native C global initializers. An argument with
   effects takes the function branch; __builtin_constant_p never evaluates it.
 */
#define Eurydice_leading_zeros64(bits, source_width)                           \
  ((__builtin_constant_p(bits) && __builtin_constant_p(source_width))          \
       ? ((uint64_t)(bits) == 0                                                \
              ? (uint32_t)(source_width)                                       \
              : (uint32_t)__builtin_clzll((unsigned long long)(bits)) -        \
                    (64U - (uint32_t)(source_width)))                          \
       : Eurydice_leading_zeros64_impl((uint64_t)(bits),                       \
                                       (uint32_t)(source_width)))
#else
#define Eurydice_leading_zeros64(bits, source_width)                           \
  Eurydice_leading_zeros64_impl((uint64_t)(bits), (uint32_t)(source_width))
#endif

#if defined(__GNUC__) || defined(__clang__)
#define EURYDICE_BIT_COUNT64(bits)                                             \
  ((uint32_t)__builtin_popcountll((uint64_t)(bits)))
#else
/* A portable runtime fallback; the function call evaluates its argument once.
 */
static inline uint32_t Eurydice_bit_count64_impl(uint64_t bits) {
  uint32_t count = 0;
  while (bits != 0) {
    bits &= bits - 1;
    ++count;
  }
  return count;
}
#define EURYDICE_BIT_COUNT64(bits) Eurydice_bit_count64_impl(bits)
#endif

// SIZEOF, ALIGNOF

/* Checked integer operations return the overflow bit and write the wrapped
   value. All result arithmetic is unsigned; signed bounds checks avoid
   overflowing C operations. */
#define EURYDICE_CHECKED_UNSIGNED(kind, type, maximum)                         \
  static inline bool Eurydice_checked_##kind##_add(type a, type b,             \
                                                   type *result) {             \
    *result = a + b;                                                           \
    return *result < a;                                                        \
  }                                                                            \
  static inline bool Eurydice_checked_##kind##_sub(type a, type b,             \
                                                   type *result) {             \
    *result = a - b;                                                           \
    return a < b;                                                              \
  }                                                                            \
  static inline bool Eurydice_checked_##kind##_mul(type a, type b,             \
                                                   type *result) {             \
    *result = a * b;                                                           \
    return b != 0 && a > (maximum) / b;                                        \
  }

#define EURYDICE_CHECKED_SIGNED(kind, type, unsigned_type, minimum, maximum)   \
  static inline bool Eurydice_checked_##kind##_add(type a, type b,             \
                                                   type *result) {             \
    unsigned_type bits = (unsigned_type)a + (unsigned_type)b;                  \
    memcpy(result, &bits, sizeof(bits));                                       \
    return b > 0 ? a > (maximum) - b : b < 0 && a < (minimum) - b;             \
  }                                                                            \
  static inline bool Eurydice_checked_##kind##_sub(type a, type b,             \
                                                   type *result) {             \
    unsigned_type bits = (unsigned_type)a - (unsigned_type)b;                  \
    memcpy(result, &bits, sizeof(bits));                                       \
    return b > 0 ? a < (minimum) + b : b < 0 && a > (maximum) + b;             \
  }                                                                            \
  static inline bool Eurydice_checked_##kind##_mul(type a, type b,             \
                                                   type *result) {             \
    unsigned_type bits = (unsigned_type)a * (unsigned_type)b;                  \
    memcpy(result, &bits, sizeof(bits));                                       \
    if (a == 0 || b == 0)                                                      \
      return false;                                                            \
    if (a > 0)                                                                 \
      return b > 0 ? a > (maximum) / b : b < (minimum) / a;                    \
    return b > 0 ? a < (minimum) / b : b < (maximum) / a;                      \
  }

EURYDICE_CHECKED_UNSIGNED(u64, uint64_t, UINT64_MAX)
EURYDICE_CHECKED_UNSIGNED(usize, size_t, SIZE_MAX)
EURYDICE_CHECKED_SIGNED(i64, int64_t, uint64_t, INT64_MIN, INT64_MAX)
EURYDICE_CHECKED_SIGNED(isize, ptrdiff_t, size_t, PTRDIFF_MIN, PTRDIFF_MAX)
#undef EURYDICE_CHECKED_UNSIGNED
#undef EURYDICE_CHECKED_SIGNED

#define Eurydice_sizeof(t, _ret_t) sizeof(t)

#define Eurydice_alignof(t, _ret_t) alignof(t)

// SLICES, ARRAYS, ETC.

// For convenience, we give these common slice types, below, a distinguished
// status and rather than emit them in the client code, we skip their
// code-generation in Cleanup3.ml and write them by hand here. This makes it
// easy to write interop code that brings those definitions in scope.

// &[u8]
typedef struct Eurydice_borrow_slice_u8_s {
  const uint8_t *ptr;
  size_t meta;
} Eurydice_borrow_slice_u8;

// &[u16]
typedef struct Eurydice_borrow_slice_i16_s {
  const int16_t *ptr;
  size_t meta;
} Eurydice_borrow_slice_i16;

// &mut [u8]
typedef struct Eurydice_mut_borrow_slice_u8_s {
  uint8_t *ptr;
  size_t meta;
} Eurydice_mut_borrow_slice_u8;

// &mut [u16]
typedef struct Eurydice_mut_borrow_slice_i16_s {
  int16_t *ptr;
  size_t meta;
} Eurydice_mut_borrow_slice_i16;

#if defined(__cplusplus)
#define KRML_CLITERAL(type) type
#else
#define KRML_CLITERAL(type) (type)
#endif

#if defined(__cplusplus) && defined(__cpp_designated_initializers) ||          \
    !(defined(__cplusplus))
#define EURYDICE_CFIELD(X) X
#else
#define EURYDICE_CFIELD(X)
#endif

#define Eurydice_array_repeat(dst, len, init, t)                               \
  ERROR "should've been desugared"

// Copy a slice with memcopy
#define Eurydice_slice_copy(dst, src, t)                                       \
  memcpy(dst.ptr, src.ptr, dst.meta * sizeof(t))

#define core_array___T__N___as_slice(len_, ptr_, t, ret_t)                     \
  (KRML_CLITERAL(ret_t){EURYDICE_CFIELD(.ptr =)(ptr_)->data,                   \
                        EURYDICE_CFIELD(.meta =) len_})

#define core_array__impl_core__clone__Clone_for__T__N___clone(                 \
    len, src, elem_type, _ret_t)                                               \
  (*(src))
#define TryFromSliceError uint8_t
#define core_array_TryFromSliceError uint8_t

// Distinguished support for some PartialEq trait implementations
// The translator restricts raw_eq to scalars and arrays with compatible
// representations.
#define Eurydice_raw_eq(a, b, t, _ret_t) (memcmp((a), (b), sizeof(t)) == 0)
//
// core::cmp::PartialEq<@Array<U, N>> for @Array<T, N>
#define Eurydice_array_eq(sz, a1, a2, t)                                       \
  (memcmp((a1)->data, (a2)->data, sz * sizeof(t)) == 0)
// core::cmp::PartialEq<&'_0 [U]> for @Array<T, N>
#define Eurydice_array_eq_slice_shared(sz, a1, s2, t, _)                       \
  (memcmp((a1)->data, (s2)->ptr, sz * sizeof(t)) == 0)
#define Eurydice_array_eq_slice_mut(sz, a1, s2, t, _)                          \
  Eurydice_array_eq_slice_shared(sz, a1, s2, t, _)

// DEPRECATED -- should no longer be generated
#define core_array_equality__impl_core__cmp__PartialEq__Array_U__N___for__Array_T__N___eq( \
    sz, a1, a2, t, _, _ret_t)                                                              \
  Eurydice_array_eq(sz, a1, a2, t)
#define core_array_equality__impl_core__cmp__PartialEq__0___Slice_U____for__Array_T__N___eq( \
    sz, a1, a2, t, _, _ret_t)                                                                \
  Eurydice_array_eq(sz, a1, ((a2)->ptr), t)
#define core_cmp_impls__impl_core__cmp__PartialEq__0_mut__B___for__1_mut__A___eq( \
    _m0, _m1, src1, src2, _0, _1, T)                                              \
  Eurydice_slice_eq(src1, src2, _, _, T, _)

#define Eurydice_slice_split_at(slice, mid, element_type, ret_t)               \
  KRML_CLITERAL(ret_t) {                                                       \
    EURYDICE_CFIELD(.fst =){EURYDICE_CFIELD(.ptr =)((slice).ptr),              \
                            EURYDICE_CFIELD(.meta =) mid},                     \
        EURYDICE_CFIELD(.snd =) {                                              \
      EURYDICE_CFIELD(.ptr =)                                                  \
      ((slice).ptr + mid), EURYDICE_CFIELD(.meta =)((slice).meta - mid)        \
    }                                                                          \
  }

#define Eurydice_slice_split_at_mut(slice, mid, element_type, ret_t)           \
  KRML_CLITERAL(ret_t) {                                                       \
    EURYDICE_CFIELD(.fst =){EURYDICE_CFIELD(.ptr =)((slice).ptr),              \
                            EURYDICE_CFIELD(.meta =) mid},                     \
        EURYDICE_CFIELD(.snd =) {                                              \
      EURYDICE_CFIELD(.ptr =)                                                  \
      ((slice).ptr + mid), EURYDICE_CFIELD(.meta =)((slice).meta - mid)        \
    }                                                                          \
  }

// Conversion of slice to an array, rewritten (by Eurydice) to name the
// destination array, since arrays are not values in C.
// N.B.: see note in karamel/lib/Inlining.ml if you change this.

#define Eurydice_slice_to_ref_array2(len_, src, arr_ptr, t_ptr, t_arr, t_err,  \
                                     t_res)                                    \
  (src.meta >= len_                                                            \
       ? ((t_res){.tag = core_result_Ok, .val = {.case_Ok = arr_ptr}})         \
       : ((t_res){.tag = core_result_Err, .val = {.case_Err = 0}}))

// CORE STUFF (conversions, endianness, ...)

// We slap extern "C" on declarations that intend to implement a prototype
// generated by Eurydice, because Eurydice prototypes are always emitted within
// an extern "C" block, UNLESS you use -fcxx17-compat, in which case, you must
// pass -DKRML_CXX17_COMPAT="" to your C++ compiler.
#if defined(__cplusplus) && !defined(KRML_CXX17_COMPAT)
extern "C" {
#endif

#define core_hint_black_box(X, _0, _1) (X)

// [ u8; 2 ]
typedef struct Eurydice_array_u8x2_s {
  uint8_t data[2];
} Eurydice_array_u8x2;

// [ u8; 4 ]
typedef struct Eurydice_array_u8x4_s {
  uint8_t data[4];
} Eurydice_array_u8x4;

// [ u8; 8 ]
typedef struct Eurydice_array_u8x8_s {
  uint8_t data[8];
} Eurydice_array_u8x8;

static inline uint16_t core_num__u16__from_le_bytes(Eurydice_array_u8x2 buf) {
  return load16_le(buf.data);
}

static inline Eurydice_array_u8x4 core_num__u32__to_be_bytes(uint32_t src) {
  // TODO: why not store32_be?
  Eurydice_array_u8x4 a;
  uint32_t x = htobe32(src);
  memcpy(a.data, &x, 4);
  return a;
}

static inline Eurydice_array_u8x4 core_num__u32__to_le_bytes(uint32_t src) {
  Eurydice_array_u8x4 a;
  store32_le(a.data, src);
  return a;
}

static inline uint32_t core_num__u32__from_le_bytes(Eurydice_array_u8x4 buf) {
  return load32_le(buf.data);
}

static inline Eurydice_array_u8x8 core_num__u64__to_le_bytes(uint64_t v) {
  Eurydice_array_u8x8 a;
  store64_le(a.data, v);
  return a;
}

static inline uint64_t core_num__u64__from_le_bytes(Eurydice_array_u8x8 buf) {
  return load64_le(buf.data);
}

static inline int64_t
core_convert_num__impl_core__convert__From_i32__for_i64__from(int32_t x) {
  return x;
}

static inline uint64_t
core_convert_num__impl_core__convert__From_u8__for_u64__from(uint8_t x) {
  return x;
}

static inline uint64_t
core_convert_num__impl_core__convert__From_u16__for_u64__from(uint16_t x) {
  return x;
}

static inline size_t
core_convert_num__impl_core__convert__From_u16__for_usize__from(uint16_t x) {
  return x;
}

// for monoed where-clauses_simple
static inline uint64_t
core_convert_num__core__convert__From___u64__u16___from(uint16_t x) {
  return x;
}

static inline size_t
core_convert_num__core__convert__From___usize__u16___from(uint16_t x) {
  return x;
}

static inline uint32_t core_num__u8__count_ones(uint8_t x0) {
#ifdef _MSC_VER
  return __popcnt(x0);
#else
  return __builtin_popcount(x0);
#endif
}

static inline uint32_t core_num__u32__count_ones(uint32_t x0) {
#ifdef _MSC_VER
  return __popcnt(x0);
#else
  return __builtin_popcount(x0);
#endif
}

static inline uint32_t core_num__i32__count_ones(int32_t x0) {
#ifdef _MSC_VER
  return __popcnt(x0);
#else
  return __builtin_popcount(x0);
#endif
}

static inline size_t
core_cmp_impls__impl_core__cmp__Ord_for_usize__min(size_t a, size_t b) {
  if (a <= b)
    return a;
  else
    return b;
}

// unsigned overflow wraparound semantics in C
static inline uint8_t core_num__u8__wrapping_sub(uint8_t x, uint8_t y) {
  return x - y;
}
static inline uint8_t core_num__u8__wrapping_add(uint8_t x, uint8_t y) {
  return x + y;
}
static inline uint8_t core_num__u8__wrapping_mul(uint8_t x, uint8_t y) {
  return x * y;
}
static inline uint16_t core_num__u16__wrapping_sub(uint16_t x, uint16_t y) {
  return x - y;
}
static inline uint16_t core_num__u16__wrapping_add(uint16_t x, uint16_t y) {
  return x + y;
}
static inline uint16_t core_num__u16__wrapping_mul(uint16_t x, uint16_t y) {
  return x * y;
}
static inline uint32_t core_num__u32__wrapping_sub(uint32_t x, uint32_t y) {
  return x - y;
}
static inline uint32_t core_num__u32__wrapping_add(uint32_t x, uint32_t y) {
  return x + y;
}
static inline uint32_t core_num__u32__wrapping_mul(uint32_t x, uint32_t y) {
  return x * y;
}
static inline uint64_t core_num__u64__wrapping_sub(uint64_t x, uint64_t y) {
  return x - y;
}
static inline uint64_t core_num__u64__wrapping_add(uint64_t x, uint64_t y) {
  return x + y;
}
static inline uint64_t core_num__u64__wrapping_mul(uint64_t x, uint64_t y) {
  return x * y;
}
static inline size_t core_num__usize__wrapping_sub(size_t x, size_t y) {
  return x - y;
}
static inline size_t core_num__usize__wrapping_add(size_t x, size_t y) {
  return x + y;
}
static inline size_t core_num__usize__wrapping_mul(size_t x, size_t y) {
  return x * y;
}

static inline int8_t core_num__i8__wrapping_add(int8_t x, int8_t y) {
  return (int8_t)((uint8_t)x + (uint8_t)y);
}
static inline int8_t core_num__i8__wrapping_sub(int8_t x, int8_t y) {
  return (int8_t)((uint8_t)x - (uint8_t)y);
}
static inline int8_t core_num__i8__wrapping_mul(int8_t x, int8_t y) {
  return (int8_t)((uint8_t)x * (uint8_t)y);
}
static inline int16_t core_num__i16__wrapping_add(int16_t x, int16_t y) {
  return (int16_t)((uint16_t)x + (uint16_t)y);
}
static inline int16_t core_num__i16__wrapping_sub(int16_t x, int16_t y) {
  return (int16_t)((uint16_t)x - (uint16_t)y);
}
static inline int16_t core_num__i16__wrapping_mul(int16_t x, int16_t y) {
  return (int16_t)((uint16_t)x * (uint16_t)y);
}
static inline int32_t core_num__i32__wrapping_add(int32_t x, int32_t y) {
  return (int32_t)((uint32_t)x + (uint32_t)y);
}
static inline int32_t core_num__i32__wrapping_sub(int32_t x, int32_t y) {
  return (int32_t)((uint32_t)x - (uint32_t)y);
}
static inline int32_t core_num__i32__wrapping_mul(int32_t x, int32_t y) {
  return (int32_t)((uint32_t)x * (uint32_t)y);
}
static inline int64_t core_num__i64__wrapping_add(int64_t x, int64_t y) {
  return (int64_t)((uint64_t)x + (uint64_t)y);
}
static inline int64_t core_num__i64__wrapping_sub(int64_t x, int64_t y) {
  return (int64_t)((uint64_t)x - (uint64_t)y);
}
static inline int64_t core_num__i64__wrapping_mul(int64_t x, int64_t y) {
  return (int64_t)((uint64_t)x * (uint64_t)y);
}
static inline int8_t core_num__i8__wrapping_neg(int8_t x) {
  return (int8_t)(-(uint8_t)x);
}
static inline int16_t core_num__i16__wrapping_neg(int16_t x) {
  return (int16_t)(-(uint16_t)x);
}
static inline int32_t core_num__i32__wrapping_neg(int32_t x) {
  return (int32_t)(-(uint32_t)x);
}
static inline int64_t core_num__i64__wrapping_neg(int64_t x) {
  return (int64_t)(-(uint64_t)x);
}

static inline uint64_t core_num__u64__rotate_left(uint64_t x0, uint32_t x1) {
  return (x0 << x1) | (x0 >> ((-x1) & 63));
}

static inline void core_ops_arith__i32__add_assign(int32_t *x0, int32_t *x1) {
  *x0 = *x0 + *x1;
}

static inline uint8_t Eurydice_bitand_pv_u8(const uint8_t *p, uint8_t v) {
  return (*p) & v;
}
static inline uint8_t Eurydice_shr_pv_u8(const uint8_t *p, int32_t v) {
  return (*p) >> v;
}
static inline uint32_t Eurydice_min_u32(uint32_t x, uint32_t y) {
  return x < y ? x : y;
}

// Return the smaller operand; equal operands retain the same value.
static inline size_t Eurydice_min_usize(size_t x, size_t y) {
  return x < y ? x : y;
}

// Invalid assumptions are undefined in Rust. Trap instead of continuing with
// invalid input.
static inline void Eurydice_assume(bool condition) {
  EURYDICE_ASSERT(condition, "invalid Rust assumption");
}

static inline uint8_t
core_ops_bit__core__ops__bit__BitAnd_u8__u8__for__0__u8___bitand(
    const uint8_t *x0, uint8_t x1) {
  return Eurydice_bitand_pv_u8(x0, x1);
}

static inline uint8_t
core_ops_bit__core__ops__bit__Shr_i32__u8__for__0__u8___shr(const uint8_t *x0,
                                                            int32_t x1) {
  return Eurydice_shr_pv_u8(x0, x1);
}

#define core_num_nonzero_private_NonZeroUsizeInner size_t
static inline core_num_nonzero_private_NonZeroUsizeInner
core_num_nonzero_private___core__clone__Clone_for_core__num__nonzero__private__NonZeroUsizeInner___clone(
    core_num_nonzero_private_NonZeroUsizeInner *x0) {
  return *x0;
}

#if defined(__cplusplus) && !defined(KRML_CXX17_COMPAT)
}
#endif

// ITERATORS

#define Eurydice_range_iter_next(iter_ptr, t, ret_t)                           \
  (((iter_ptr)->start >= (iter_ptr)->end)                                      \
       ? (KRML_CLITERAL(ret_t){EURYDICE_CFIELD(.tag =) 0,                      \
                               EURYDICE_CFIELD(.f0 =) 0})                      \
       : (KRML_CLITERAL(ret_t){EURYDICE_CFIELD(.tag =) 1,                      \
                               EURYDICE_CFIELD(.f0 =)(iter_ptr)->start++}))

#define core_iter_range__impl_core__iter__traits__iterator__Iterator_A__for_core__ops__range__Range_A___TraitClause0___next \
  Eurydice_range_iter_next

// See note in karamel/lib/Inlining.ml if you change this
#define Eurydice_into_iter(x, t, _ret_t, _) (x)
#define core_iter_traits_collect__impl_core__iter__traits__collect__IntoIterator_Clause1_Item__I__for_I__into_iter \
  Eurydice_into_iter

// STRINGS

typedef char Eurydice_c_char_t;
typedef const Eurydice_c_char_t *Prims_string;
typedef void Eurydice_c_void_t;

// UNSAFE CODE

#define core_slice___Slice_T___as_mut_ptr(x, t, _) (x.ptr)
#define core_mem_size_of(t, _) (sizeof(t))
#define core_slice_raw_from_raw_parts_mut(ptr, len, _0, _1)                    \
  (KRML_CLITERAL(Eurydice_slice){(void *)(ptr), len})
#define core_slice_raw_from_raw_parts(ptr, len, _0, _1)                        \
  (KRML_CLITERAL(Eurydice_slice){(void *)(ptr), len})

// FIXME: add dedicated extraction to extract NonNull<T> as T*
#define core_ptr_non_null_NonNull void *

// PRINTING
//
// This is temporary. Ultimately we want to be able to extract all of this.

// Opaque references and extracted definitions share the same nominal struct
// tag.
typedef struct core_fmt_Formatter_s core_fmt_Formatter;
typedef struct core_fmt_Formatter______s core_fmt_Formatter_____;
#define core_fmt_rt__core__fmt__rt__Argument__a___new_display(x1, x2, x3, x4)  \
  NULL

// BOXES

#ifndef EURYDICE_MALLOC
#define EURYDICE_MALLOC malloc
#endif

#ifndef EURYDICE_REALLOC
#define EURYDICE_REALLOC realloc
#endif

#ifndef EURYDICE_FREE
#define EURYDICE_FREE free
#endif

/* Free Global storage through the same configurable hook used for allocation.
 * Empty slices and Rust ZST dangling pointers are not allocator-owned storage.
 */
static inline void Eurydice_free_storage2(void *pointer, bool has_storage) {
  if (has_storage)
    EURYDICE_FREE(pointer);
}

#define Eurydice_free_storage(pointer, has_storage, T, _)                      \
  Eurydice_free_storage2((pointer), (has_storage))

static inline char *malloc_and_init(size_t sz, char *init) {
  char *ptr = (char *)EURYDICE_MALLOC(sz);
  if (ptr != NULL)
    memcpy(ptr, init, sz);
  return ptr;
}

#define Eurydice_box_new(init, t, t_dst)                                       \
  ((t_dst)(malloc_and_init(sizeof(t), (char *)(&init))))

// Initializer for array of size zero
#define Eurydice_empty_array(t, t_dst) ((t_dst){.data = {}})

#define Eurydice_box_new_array(len, ptr, t, t_dst)                             \
  ((t_dst)(malloc_and_init(len * sizeof(t), (char *)(ptr))))

// FIXME this needs to handle allocation failure errors, but this seems hard to
// do without evaluating malloc_and_init twice...
#define alloc_boxed__alloc__boxed__Box_T___try_new(init, t, t_ret)             \
  ((t_ret){.tag = core_result_Ok,                                              \
           .f0 = (t *)malloc_and_init(sizeof(t), (char *)(&init))})

// VECTORS

// We adapt the layout of https://doc.rust-lang.org/std/vec/struct.Vec.html,
// dispensing with the nested RawVec -- basically, we follow what the
// documentation says. Just like Eurydice_slice, we keep sizes in number of
// elements. This means we pass three words by value whenever we carry a vector
// around. Things that modify the vector take &mut's in Rust, or a Eurydice_vec*
// in C.
//
// Another design choice: just like Eurydice_slice, we treat Eurydice_vec as an
// opaque type, and rely on macros receiving their type arguments at call-site
// to perform necessary casts. A downside is that anything that looks into the
// definition of Eurydice_vec must be exposed (from the eurydice point of view)
// as an external -- see, for instance, Eurydice_vec_failed, below.
typedef struct {
  char *ptr;
  size_t len;      /* current length, in elements */
  size_t capacity; /* the size of the allocation, in number of elements */
} Eurydice_vec, alloc_vec_Vec;

/* Construct an allocation-free Global vector. The dangling address must be
 * non-null and aligned even for an empty vector. Rust zero-sized elements have
 * unbounded capacity. */
static inline Eurydice_vec Eurydice_vec_empty2(size_t element_size,
                                               size_t element_alignment) {
  return (Eurydice_vec){.ptr = (char *)(uintptr_t)element_alignment,
                        .len = 0,
                        .capacity = element_size == 0 ? SIZE_MAX : 0};
}

#define Eurydice_vec_empty(size, alignment, T, _)                              \
  Eurydice_vec_empty2((size), (alignment))

/* Release a Global vector's backing allocation after its elements have been
 * destroyed. The translator supplies Rust's non-ZST fact; empty capacity and
 * ZST dangling pointers must never reach the allocation hook. */
static inline void Eurydice_vec_free_storage2(Eurydice_vec *vector,
                                              bool has_storage) {
  if (has_storage && vector->capacity != 0)
    EURYDICE_FREE(vector->ptr);
}

#define Eurydice_vec_free_storage(vector, has_storage, T, _)                   \
  Eurydice_vec_free_storage2((vector), (has_storage))

/* Allocate uninitialized spare capacity; length remains zero. Rust ZSTs and
 * zero capacity use aligned dangling pointers and perform no allocation.
 * Check both the Rust byte bound and translated C storage before multiplying;
 * unsupported alignment and allocation failure terminate rather than produce
 * an invalid vector. This path only accepts translator-validated element types.
 */
static inline Eurydice_vec Eurydice_vec_with_capacity2(size_t capacity,
                                                       size_t element_size,
                                                       size_t element_alignment,
                                                       size_t storage_size) {
  Eurydice_vec value = Eurydice_vec_empty2(element_size, element_alignment);
  if (element_size == 0 || capacity == 0)
    return value;
  if (storage_size == 0 || element_alignment == 0 ||
      capacity > (size_t)PTRDIFF_MAX / element_size ||
      capacity > (size_t)PTRDIFF_MAX / storage_size ||
      element_alignment > alignof(max_align_t) ||
      storage_size % element_alignment != 0) {
    KRML_HOST_EPRINTF("unsupported or overflowing Vec capacity layout\n");
    KRML_HOST_EXIT(255);
  }
  char *storage = (char *)EURYDICE_MALLOC(capacity * storage_size);
  if (storage == NULL) {
    KRML_HOST_EPRINTF("Vec allocation failed\n");
    KRML_HOST_EXIT(255);
  }
  value.ptr = storage;
  value.capacity = capacity;
  return value;
}

#define Eurydice_vec_with_capacity(capacity, size, alignment, stride, T, _)    \
  Eurydice_vec_with_capacity2((capacity), (size), (alignment), (stride))

/* Allocate one translated, uninitialized C object, not Rust's pre-lowering
 * byte extent: tagged C enums may need more storage than Rust niche layouts.
 * OOM, overflow and unsupported alignments use the checked allocation path.
 * Zero-sized Rust objects need no allocation even if C uses a dummy field. */
static inline void *Eurydice_box_uninit2(size_t size, size_t alignment,
                                         size_t stride) {
  return Eurydice_vec_with_capacity2(1, size, alignment, stride).ptr;
}

#define Eurydice_box_uninit(size, alignment, stride, T, Ret)                   \
  ((Ret)Eurydice_box_uninit2((size), (alignment), (stride)))

/* Reserve len + additional slots without initializing or dropping any values.
 * Rust and C byte limits are checked by the allocation helper before copying;
 * zero-sized types still need the length-overflow check but no allocation. */
static inline void Eurydice_vec_reserve2(Eurydice_vec *vector,
                                         size_t additional, size_t element_size,
                                         size_t element_alignment,
                                         size_t storage_size) {
  if (additional > SIZE_MAX - vector->len) {
    KRML_HOST_EPRINTF("Vec length overflow\n");
    KRML_HOST_EXIT(255);
  }
  size_t required = vector->len + additional;
  if (element_size == 0 || required <= vector->capacity)
    return;
  size_t minimum = element_size == 1 ? 8 : (element_size <= 1024 ? 4 : 1);
  if (vector->capacity > SIZE_MAX / 2) {
    KRML_HOST_EPRINTF("Vec capacity overflow\n");
    KRML_HOST_EXIT(255);
  }
  size_t capacity = vector->capacity * 2;
  if (capacity < required)
    capacity = required;
  if (capacity < minimum)
    capacity = minimum;
  Eurydice_vec grown = Eurydice_vec_with_capacity2(
      capacity, element_size, element_alignment, storage_size);
  if (vector->len != 0)
    memcpy(grown.ptr, vector->ptr, vector->len * storage_size);
  if (vector->capacity != 0)
    EURYDICE_FREE(vector->ptr);
  grown.len = vector->len;
  *vector = grown;
}

#define Eurydice_vec_reserve(vector, additional, size, align, stride, T, _)    \
  Eurydice_vec_reserve2((vector), (additional), (size), (align), (stride))

/* Exact reservation uses the required length rather than amortized growth. */
static inline void Eurydice_vec_reserve_exact2(Eurydice_vec *vector,
                                               size_t additional,
                                               size_t element_size,
                                               size_t element_alignment,
                                               size_t storage_size) {
  if (additional > SIZE_MAX - vector->len) {
    KRML_HOST_EPRINTF("Vec length overflow\n");
    KRML_HOST_EXIT(255);
  }
  size_t required = vector->len + additional;
  if (element_size == 0 || required <= vector->capacity)
    return;
  Eurydice_vec grown = Eurydice_vec_with_capacity2(
      required, element_size, element_alignment, storage_size);
  if (vector->len != 0)
    memcpy(grown.ptr, vector->ptr, vector->len * storage_size);
  if (vector->capacity != 0)
    EURYDICE_FREE(vector->ptr);
  grown.len = vector->len;
  *vector = grown;
}

#define Eurydice_vec_reserve_exact(vector, additional, size, align, stride, T, \
                                   _)                                          \
  Eurydice_vec_reserve_exact2((vector), (additional), (size), (align), (stride))

/* Discard unused capacity while moving elements, not cloning or dropping them.
 * Empty non-ZST vectors release their allocation before becoming empty boxes.
 */
static inline void *Eurydice_vec_into_boxed_data2(Eurydice_vec vector,
                                                  size_t size, size_t alignment,
                                                  size_t stride) {
  if (size == 0)
    return (void *)(uintptr_t)alignment;
  if (vector.len == vector.capacity)
    return vector.ptr;
  Eurydice_vec boxed =
      Eurydice_vec_with_capacity2(vector.len, size, alignment, stride);
  if (vector.len != 0)
    memcpy(boxed.ptr, vector.ptr, vector.len * stride);
  if (vector.capacity != 0)
    EURYDICE_FREE(vector.ptr);
  return boxed.ptr;
}

#define Eurydice_vec_into_boxed_data(vector, size, align, stride, T, Ret)      \
  ((Ret)Eurydice_vec_into_boxed_data2((vector), (size), (align), (stride)))

/* Recover a Global boxed slice allocation without copying or cloning elements;
 * its initialized length is its allocation capacity, except for ZST storage. */
static inline Eurydice_vec
Eurydice_vec_from_boxed_parts2(void *pointer, size_t length, size_t size) {
  return (Eurydice_vec){.ptr = (char *)pointer,
                        .len = length,
                        .capacity = size == 0 ? SIZE_MAX : length};
}

#define Eurydice_vec_from_boxed_slice(source, size, T, Ret)                    \
  Eurydice_vec_from_boxed_parts2((source).ptr, (source).meta, (size))

/* Push moves one evaluated value after reserving a spare slot. */
static inline void Eurydice_vec_push2(Eurydice_vec *vector, const void *value,
                                      size_t element_size,
                                      size_t element_alignment,
                                      size_t storage_size) {
  Eurydice_vec_reserve2(vector, 1, element_size, element_alignment,
                        storage_size);
  if (element_size != 0)
    memcpy(vector->ptr + vector->len * storage_size, value, storage_size);
  ++vector->len;
}

static inline void Eurydice_vec_push_zst2(Eurydice_vec *vector) {
  if (vector->len == SIZE_MAX) {
    KRML_HOST_EPRINTF("Vec length overflow\n");
    KRML_HOST_EXIT(255);
  }
  ++vector->len;
}

/* The temporary accepts arbitrary expressions, including returned structs,
 * without taking their address as an lvalue or evaluating them twice. */
#define Eurydice_vec_push(vector, value, size, alignment, T, _)                \
  do {                                                                         \
    __typeof__(value) eurydice_pushed_value = (value);                         \
    Eurydice_vec_push2((vector), &eurydice_pushed_value, (size), (alignment),  \
                       sizeof(eurydice_pushed_value));                         \
  } while (0)
#define Eurydice_vec_push_zst(vector, T, _) Eurydice_vec_push_zst2((vector))

/* Append bytes under either a proven Copy-clone or an unsafe raw-move contract.
 * Source must remain valid and not overlap destination after growth. Check
 * lengths before allocation or pointer math; never run destructors for moved
 * elements. */
static inline void Eurydice_vec_extend_copy2(Eurydice_vec *vector,
                                             const void *source, size_t count,
                                             size_t element_size,
                                             size_t element_alignment,
                                             size_t storage_size) {
  Eurydice_vec_reserve2(vector, count, element_size, element_alignment,
                        storage_size);
  size_t length = vector->len + count;
  if (element_size == 0) {
    vector->len = length;
    return;
  }
  if (count != 0)
    memcpy(vector->ptr + vector->len * storage_size, source,
           count * storage_size);
  vector->len = length;
}

#define Eurydice_vec_extend_copy_shared(vector, source, size, align, stride,   \
                                        T, _)                                  \
  do {                                                                         \
    __typeof__(source) eurydice_copy_source = (source);                        \
    Eurydice_vec_extend_copy2((vector), eurydice_copy_source.ptr,              \
                              eurydice_copy_source.meta, (size), (align),      \
                              (stride));                                       \
  } while (0)
#define Eurydice_vec_extend_copy_mut Eurydice_vec_extend_copy_shared

/* Fill newly initialized slots with copies of an already-evaluated Copy value.
 * Shrinking changes length only, because the translator proves no drop is due.
 */
static inline void Eurydice_vec_resize_copy2(Eurydice_vec *vector,
                                             size_t length, const void *value,
                                             size_t element_size,
                                             size_t element_alignment,
                                             size_t storage_size) {
  if (length > vector->len) {
    Eurydice_vec_reserve2(vector, length - vector->len, element_size,
                          element_alignment, storage_size);
    if (element_size != 0)
      for (size_t i = vector->len; i < length; ++i)
        memcpy(vector->ptr + i * storage_size, value, storage_size);
  }
  vector->len = length;
}

/* Construct len initialized Copy elements with exactly the requested spare
 * capacity. Zero count allocates nothing; the helper still checks byte bounds.
 */
static inline Eurydice_vec
Eurydice_vec_from_elem_copy2(const void *value, size_t length,
                             size_t element_size, size_t element_alignment,
                             size_t storage_size) {
  Eurydice_vec vector = Eurydice_vec_with_capacity2(
      length, element_size, element_alignment, storage_size);
  if (element_size != 0)
    for (size_t i = 0; i < length; ++i)
      memcpy(vector.ptr + i * storage_size, value, storage_size);
  vector.len = length;
  return vector;
}

static inline Eurydice_vec Eurydice_vec_from_elem_zst2(size_t length,
                                                       size_t alignment) {
  Eurydice_vec vector = Eurydice_vec_empty2(0, alignment);
  vector.len = length;
  return vector;
}

#define Eurydice_vec_resize_copy(vector, length, value, size, align, stride,   \
                                 T, _)                                         \
  Eurydice_vec_resize_copy2((vector), (length), (value), (size), (align),      \
                            (stride))
#define Eurydice_vec_resize_zst(vector, length, T, _)                          \
  ((void)((vector)->len = (length)))
#define Eurydice_vec_from_elem_copy(value, length, size, align, stride, T, _)  \
  Eurydice_vec_from_elem_copy2((value), (length), (size), (align), (stride))
#define Eurydice_vec_from_elem_zst(length, alignment, T, _)                    \
  Eurydice_vec_from_elem_zst2((length), (alignment))
#define Eurydice_vec_length(v, T, _) ((v)->len)
#define Eurydice_vec_capacity(v, element_size, T, _)                           \
  ((element_size) == 0 ? SIZE_MAX : (v)->capacity)
#define Eurydice_vec_data_shared(v, T, Ret) ((Ret)((v)->ptr))
#define Eurydice_vec_data_mut(v, T, Ret) ((Ret)((v)->ptr))

/* Change the initialized length without allocating, initializing, or dropping
 * elements. Rust's unsafe caller contract supplies initialization; reject an
 * invalid capacity before changing the vector. ZST capacity is always SIZE_MAX.
 */
static inline void Eurydice_vec_set_length2(Eurydice_vec *v, size_t length,
                                            size_t element_size) {
  size_t capacity = element_size == 0 ? SIZE_MAX : v->capacity;
  if (length > capacity) {
    KRML_HOST_EPRINTF("Vec::set_len exceeds capacity\n");
    KRML_HOST_EXIT(255);
  }
  v->len = length;
}

#define Eurydice_vec_set_length(v, length, size, T, _)                         \
  Eurydice_vec_set_length2((v), (length), (size))

// This is a helper that Eurydice has special knowledge about. Essentially,
// allocation functions return a result type that has been monomorphized, say,
// Result_XY; this means we need to do something like:
//   Eurydice_vec v = try_with_capacity(len, sz);
//   Result_XY r = v.ptr == NULL ? (Result_XY) { .tag = core_result_Ok, .case_Ok
//   = v }
//     : (Result_XY) { .tag = core_result_Error, .case_Error = ... };
// but with a macro (since we don't have templates).
// However, unless we allow statement-expressions (GCC extension), we cannot do
// the above with an expression, since we need to name the result of
// try_with_capacity to avoid evaluating it twice.
static inline Eurydice_vec Eurydice_vec_alloc2(size_t len, size_t element_sz) {
  return ((Eurydice_vec){.ptr = (char *)EURYDICE_MALLOC(len * element_sz),
                         .len = len,
                         .capacity = len});
}

#define Eurydice_vec_alloc(len, t, _) (Eurydice_vec_alloc2((len), sizeof(t)))
#define Eurydice_vec_overflows(len, t, _) (!((len) <= SIZE_MAX / (sizeof(t))))
#define Eurydice_vec_failed(v, _, _1) ((v).ptr == NULL)
#define Eurydice_layout(t, _)                                                  \
  ((core_alloc_layout_Layout){.size = sizeof(t), .align = _Alignof(t)})

#define alloc_vec__alloc__vec__Vec_T___resize(                                 \
    /* Eurydice_vec * */ v, /* size_t */ new_len, /* T */ elt, T, _0, _1)      \
  do {                                                                         \
    if (new_len <= (v)->capacity)                                              \
      (v)->len = new_len;                                                      \
    else {                                                                     \
      (v)->ptr = EURYDICE_REALLOC((v)->ptr, new_len * sizeof(T));              \
      /* TODO: check success? Rust function is infallible */                   \
      for (size_t i = (v)->len; i < new_len; i++)                              \
        ((T *)(v)->ptr)[i] = elt;                                              \
      (v)->len = new_len;                                                      \
      (v)->capacity = new_len;                                                 \
    }                                                                          \
  } while (0)

#define alloc_vec__alloc__vec__Vec_T___into_boxed_slice(/* Eurydice_vec */ v,  \
                                                        T, _0, _1)             \
  ((Eurydice_slice){.ptr = (v).ptr, .len = (v).len})

#define alloc_boxed__alloc__boxed__Box_T___from_raw(x, _0, _1) (x)
#define alloc_boxed__alloc__boxed__Box_T___into_raw(x, _0, _1) (x)
