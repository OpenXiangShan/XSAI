#ifndef XSAI_EVU_MXINT4_H
#define XSAI_EVU_MXINT4_H

#include <stddef.h>
#include "evu_native_arithmetic.h"

enum { XV_MXI4_G = 32, XV_MXI4_BYTES = 16 };
enum xv_mxi4_path { XV_MXI4_AUTO, XV_MXI4_MEMORY, XV_MXI4_VRF, XV_MXI4_SCALAR, XV_MXI4_VRF_CARRY };

/* Four-bit signed values, even lane in the low nibble. Weight payload and
 * scale arrays are separate, both indexed [output][ceil(K/32)]. */
typedef struct { uint8_t bytes[XV_MXI4_BYTES]; } xv_mxi4_payload;
typedef union { uint32_t bits; float value; } xv_mxi4_word;

static inline void xv_mxi4_wait(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static inline unsigned xv_mxi4_scale(unsigned max_bf16) {
  if (!max_bf16) return 127;
  unsigned exp = max_bf16 >> 7;
  unsigned adjust = 2 - ((max_bf16 & 127) > 96);
  return exp > adjust ? exp - adjust : 0;
}

/* Encode one finite BF16 value exactly, including BF16 subnormals.
 * Keep the implicit leading bit separate from the unbiased exponent. */
static inline unsigned xv_mxi4_nibble(uint16_t bits, unsigned scale, unsigned *flags) {
  unsigned exp = (bits >> 7) & 255;
  unsigned sig = (bits & 127) | (exp ? 128 : 0);
  int shift = 7 + (int)scale - (int)(exp ? exp : 1);
  unsigned mag = 0;
  if (shift < 9 && sig) {
    if (shift <= 0) {
      mag = shift < -3 ? 16 : sig << -shift;
    } else {
      const unsigned half = 1u << (shift - 1);
      mag = (sig + half - 1 + ((sig >> shift) & 1)) >> shift;
    }
  }
  unsigned limit = bits >> 15 ? 8 : 7;
  if (mag > limit) {
    mag = limit;
    if (flags) *flags |= 16;
  } else if (flags && sig && shift > 0 && (shift >= 9 || (sig & ((1u << shift)-1)))) {
    *flags |= 1;
  }
  return bits >> 15 ? (-mag & 15) : mag;
}

/* Reusable offline weight encoder or portable activation fallback. */
static inline int xv_mxi4_pack_flags(const uint16_t *src, unsigned count,
                        xv_mxi4_payload *dst, uint8_t *scale, unsigned *flags) {
  if (count > 32 || (!src && count) || !dst || !scale) return -1;
  unsigned max = 0;
  for (unsigned i = 0; i < count; ++i) {
    unsigned mag = src[i] & 0x7fff;
    if (mag >= 0x7f80) return -1;
    if (mag > max) max = mag;
  }
  unsigned code = xv_mxi4_scale(max);
  for (unsigned i = 0; i < 32; i += 2) {
    unsigned lo = i < count ? xv_mxi4_nibble(src[i], code, flags) : 0;
    unsigned hi = i + 1 < count ? xv_mxi4_nibble(src[i + 1], code, flags) : 0;
    dst->bytes[i / 2] = lo | (hi << 4);
  }
  *scale = code;
  return 0;
}

static inline int xv_mxi4_pack(const uint16_t *src, unsigned count,
                              xv_mxi4_payload *dst, uint8_t *scale) {
  return xv_mxi4_pack_flags(src,count,dst,scale,NULL);
}

/* EVU-resident scale(V4 lane 0) and activation payload(V8). Scratch
 * v1..v11. Input is a full, finite group; projection zero-pads its tail.
 * For normal BF16 with significand m in [1,2), e=E-2 when m<=7/4,
 * otherwise e=E-1. Every BF16 subnormal clamps to code 0.
 * Constants are VL=1 little-endian uint32s in v12..v19. */
static inline void xv_mxi4_constants(void) {
  static const uint32_t c[] = {0, 1, 2, 23, 0x7fffff, 0x600000, 127};
  xv_setvli(1, 0x10);
  XV_LOAD_E0(12,c);     XV_LOAD_E0(13,c + 1); XV_LOAD_E0(14,c + 2);
  XV_LOAD_E0(15,c + 3); XV_LOAD_E0(16,c + 4); XV_LOAD_E0(17,c + 5);
  XV_LOAD_E0(18,c + 6);
}

static inline void xv_mxi4_encode_evu(const uint16_t *src) {
  xv_setvli(32, 8);
  XV_LOAD(1, src, 1);
  xv_setvli(32, 0x10);
  XV_CVT_F32_BF16(2, 1);
  XV_FABS(3, 2, 2);
  XV_FREDUCE_MAX(4, 12, 3, 2);
  XV_SLIDEDOWN(6,16,2,2);
  xv_setvli(1, 0x10);
  XV_BINARY(0x21, 3,15,4,2);   /* exponent */
  XV_BINARY(0x03, 5,16,4,2);   /* fraction */
  XV_BINARY(0x26, 7,17,5,2);
  XV_BINARY(0x02, 7,17,7,2);   /* max(frac - 0x600000, 0) */
  XV_BINARY(0x25, 7,13,7,2);
  XV_BINARY(0x01, 3,7,3,2);
  XV_BINARY(0x26, 3,14,3,2);
  XV_BINARY(0x02, 3,14,3,2);   /* clamped scale code */
  XV_BINARY(0x25, 5,13,4,2);
  XV_BINARY(0x02, 5,13,5,2);   /* all ones if amax=0 */
  XV_BINARY(0x03, 5,18,5,2);
  XV_BINARY(0x04, 4,5,3,2);
  xv_setvli(16, 0x10);
  XV_NATIVE(8,2,4,XV_NATIVE_MATRIX_OPERAND,XV_CVT_F32_MXI4);
  XV_NATIVE(9,6,4,XV_NATIVE_MATRIX_OPERAND,XV_CVT_F32_MXI4);
}

static inline void xv_mxi4_merge(enum xv_mxi4_path path, xv_mxi4_payload *scratch) {
  if (path == XV_MXI4_MEMORY) {
    xv_setvli(8, 0);
    XV_STORE(8, scratch->bytes, 0);
    XV_STORE(9, scratch->bytes + 8, 0);
    xv_mxi4_wait();
    xv_setvli(16, 0);
    XV_LOAD(8, scratch->bytes, 0);
  } else {
    xv_setvli(16, 0);
    XV_SLIDEUP(8,8,9,0);
  }
}

static inline int xv_mxi4_lane(const xv_mxi4_payload *p, unsigned i) {
  unsigned nibble = (p->bytes[i >> 1] >> (4*(i & 1))) & 15;
  return (int)(nibble ^ 8) - 8;
}

static inline float xv_mxi4_factor(uint8_t code) {
  xv_mxi4_word scale = { .bits = code ? (uint32_t)code << 23 : 0x00400000 };
  return scale.value;
}

/* Scalar RV64F fallback uses explicit RNE at each of the three FP32
 * boundaries, including when the caller has selected a different core frm. */
static inline float xv_mxi4_scalar_dot(const xv_mxi4_payload *a, uint8_t sa,
                                     const xv_mxi4_payload *w, uint8_t sw, float seed) {
  int sum = 0;
  for (unsigned i = 0; i < 32; ++i) sum += xv_mxi4_lane(a,i) * xv_mxi4_lane(w,i);
  float x = sum, as = xv_mxi4_factor(sa), ws = xv_mxi4_factor(sw);
  __asm__ volatile ("fmul.s %0,%0,%1,rne" : "+f"(x) : "f"(as));
  __asm__ volatile ("fmul.s %0,%0,%1,rne" : "+f"(x) : "f"(ws));
  __asm__ volatile ("fadd.s %0,%0,%1,rne" : "+f"(x) : "f"(seed));
  return x;
}

/* Optional group-boundary inspection and profiling. Set to NULL in a
 * normal kernel invocation. prefix is group-major [groups][outputs].
 * Timing hooks fence the EVU and perturb overlap; the nonprofiled path
 * executes no group-boundary timing reads. */
typedef struct {
  uint32_t *prefix;
  xv_mxi4_payload *activation;
  uint8_t *scale;
  uint64_t phase[4];  /* encode, merge, dot+carry, final writeback */
  uint64_t first[3];
  int timed;
} xv_mxi4_observer;

/* Load the two UE8M0 metadata words
 * into lanes 1 and 2; the dot writes only lane 0 and preserves both. */
#define XV_MXI4_NATIVE_DOT(vd, col) do { \
  const size_t idx_ = (col)*groups + g; \
  xv_setvli(16,0); \
  XV_LOAD(10, w + idx_,0); \
  xv_setvli(1,0); \
  XV_LOAD(7, ws + idx_,0); \
  xv_setvli(2,0x10); \
  XV_SLIDEUP(vd,1,4,2); \
  xv_setvli(3,0x10); \
  XV_SLIDEUP(vd,2,7,2); \
  xv_setvli(32,0x10); \
  XV_NATIVE(vd,8,10,XV_NATIVE_MATRIX_OPERAND,XV_DOT_MXI4); \
} while (0)

#define XV_MXI4_CARRY_OP(op, target) do { \
  op(20,(target)); \
  if (n > 1) op(21,(target)+1); \
  if (n > 2) op(22,(target)+2); \
  if (n > 3) op(23,(target)+3); \
} while (0)

static inline uint64_t xv_mxi4_cycles(void) {
  uint64_t cycles;
  __asm__ volatile ("rdcycle %0" : "=r"(cycles) :: "memory");
  return cycles;
}

static inline void xv_mxi4_tick(xv_mxi4_observer *obs, unsigned phase, size_t g,
                               uint64_t *prev) {
  if (obs && obs->timed) {
    xv_mxi4_wait();
    uint64_t now = xv_mxi4_cycles();
    obs->phase[phase] += now - *prev;
    if (!g && phase < 3) obs->first[phase] = now - *prev;
    *prev = now;
  }
}

/* One BF16 input row and an arbitrary number of prepared weight rows.
 * fp32[n] and bf16[n] are caller-owned, nonoverlapping outputs. W payload
 * is contiguous row-major [n][groups]; so is ws. Source buffers and
 * observer arrays must not alias outputs or each other. Invalid input
 * is rejected before output publication. k=0 produces positive zeros.
 * Call with enabled ABI2 EVU CSR access. AUTO checks feature bits once;
 * all paths use base BF16 output CVT. Clobbers v1..v19, VL/VTYPE, accrued
 * v20..v23 when four seeds are resident, and EVU FP flags. The RV64 fallback forwards conversion and dot flags to
 * the EVU sticky register and restores the caller's original core fflags.
 * Return resolved path (>0), -1 invalid or -2 unsupported configuration. */
static inline int xv_mxi4_project(const uint16_t *x, size_t k,
      const xv_mxi4_payload *w, const uint8_t *ws, size_t n,
      float *fp32, uint16_t *bf16, enum xv_mxi4_path path, xv_mxi4_observer *obs) {
  const size_t groups = k/32 + (k%32 != 0);
  if ((!x && k) || ((!w || !ws) && groups && n) || ((!fp32 || !bf16) && n) ||
      k > SIZE_MAX/sizeof(*x) || (groups && n > SIZE_MAX/sizeof(*w)/groups) ||
      n > SIZE_MAX/sizeof(*fp32) || (unsigned)path > XV_MXI4_VRF_CARRY) return -1;
  if (xv_init(512, XV_CAP_CVT_BF16 | XV_CAP_RETURNED_VL)) return -2;
  int native = !xv_init(512, XV_CAP_MATRIX_OPERANDS | XV_CAP_RVV_MATH | XV_CAP_GATHER_IMM);
  if (path == XV_MXI4_AUTO)
    path = !native ? XV_MXI4_SCALAR : n <= 4 ? XV_MXI4_VRF_CARRY : XV_MXI4_VRF;
  if (path == XV_MXI4_VRF_CARRY && n > 4) return -1;
  if (path != XV_MXI4_SCALAR && !native) return -2;
  for (size_t i = 0; i < k; i++) if ((x[i] & 0x7f80) == 0x7f80) return -1;
  for (size_t i = 0; i < n*groups; i++) if (ws[i] == 255) return -1;
  for (size_t i = 0; i < n; i++) fp32[i] = 0;
  if (!n) return path;
  unsigned saved_core = 0, software_flags = 0;
  if (path == XV_MXI4_SCALAR)
    __asm__ volatile ("fsflags %0,zero" : "=r"(saved_core) :: "memory");
  if (path != XV_MXI4_SCALAR) xv_mxi4_constants();
  if (path == XV_MXI4_VRF_CARRY) {
    xv_setvli(1,0x10);
    XV_MXI4_CARRY_OP(XV_LOAD_E0,fp32);
  }
  uint64_t prev = 0;
  if (obs && obs->timed) { xv_mxi4_wait(); prev = xv_mxi4_cycles(); }
  for (size_t g = 0; g < groups; g++) {
    const uint16_t *src = x + 32*g;
    unsigned count = k - 32*g < 32 ? k - 32*g : 32;
    uint16_t padded[32] __attribute__((aligned(64)));
    xv_mxi4_payload a __attribute__((aligned(64)));
    uint8_t sa = 0;
    if (path == XV_MXI4_SCALAR) {
      xv_mxi4_pack_flags(src, count, &a, &sa, &software_flags);
    } else {
      if (count < 32) {
        for (unsigned i = 0; i < 32; ++i) padded[i] = i < count ? src[i] : 0;
        src = padded;
      }
      xv_mxi4_encode_evu(src);
    }
    xv_mxi4_tick(obs,0,g,&prev);
    if (path != XV_MXI4_SCALAR) xv_mxi4_merge(path, &a);
    xv_mxi4_tick(obs,1,g,&prev);
    if (obs && (obs->activation || obs->scale)) {
      if (path != XV_MXI4_SCALAR) {
        uint32_t scale;
        xv_setvli(16,0);
        XV_STORE(8,&a,0);
        xv_setvli(1,0x10);
        XV_STORE_E0(4,&scale);
        xv_mxi4_wait();
        sa = scale;
      }
      if (obs->activation) obs->activation[g] = a;
      if (obs->scale) obs->scale[g] = sa;
    }
    if (path == XV_MXI4_VRF_CARRY) {
      XV_MXI4_NATIVE_DOT(20,0);
      if (n > 1) XV_MXI4_NATIVE_DOT(21,1);
      if (n > 2) XV_MXI4_NATIVE_DOT(22,2);
      if (n > 3) XV_MXI4_NATIVE_DOT(23,3);
      if (obs && obs->prefix) {
        uint32_t *group_prefix = obs->prefix + g*n;
        XV_MXI4_CARRY_OP(XV_STORE_E0,group_prefix);
      }
    } else {
      for (size_t col = 0; col < n; ++col) {
        if (path == XV_MXI4_SCALAR) {
          const size_t idx = col*groups + g;
          fp32[col] = xv_mxi4_scalar_dot(&a,sa,w+idx,ws[idx],fp32[col]);
        } else {
          xv_setvli(1,0x10);
          XV_LOAD_E0(11,fp32+col);
          XV_MXI4_NATIVE_DOT(11,col);
          XV_STORE_E0(11,fp32+col);
        }
      }
      if (path != XV_MXI4_SCALAR) xv_mxi4_wait();
      if (obs && obs->prefix) {
        for (size_t col = 0; col < n; ++col) {
          xv_mxi4_word prefix = {.value = fp32[col]};
          obs->prefix[g*n + col] = prefix.bits;
        }
      }
    }
    xv_mxi4_tick(obs,2,g,&prev);
  }
  if (path == XV_MXI4_VRF_CARRY) {
    xv_setvli(1,0x10);
    XV_MXI4_CARRY_OP(XV_STORE_E0,fp32);
    xv_mxi4_wait();
  }
  if (path == XV_MXI4_SCALAR) {
    unsigned dot_flags;
    __asm__ volatile ("fsflags %0,%1" : "=r"(dot_flags) : "r"(saved_core) : "memory");
    XV_CSR_WRITE(XV_EFFLAGS, XV_CSR_READ(XV_EFFLAGS) | dot_flags | software_flags);
  }
  for (size_t i = 0; i < n;) {
    unsigned vl = xv_setvli(n - i < 128 ? n-i : 128, 0x10);
    XV_LOAD(1,fp32+i,2);
    XV_CVT_BF16_F32(2,1);
    xv_setvli(vl,8);
    XV_STORE(2,bf16+i,1);
    i += vl;
  }
  xv_mxi4_wait();
  xv_mxi4_tick(obs,3,groups,&prev);
  return path;
}

#undef XV_MXI4_NATIVE_DOT
#undef XV_MXI4_CARRY_OP

#endif
