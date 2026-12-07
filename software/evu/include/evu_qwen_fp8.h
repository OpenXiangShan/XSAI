#ifndef XSAI_EVU_QWEN_FP8_H
#define XSAI_EVU_QWEN_FP8_H

#include "evu_csr.h"

enum { XV_QWEN_G128 = 128 };
typedef struct {
  uint8_t codes[XV_QWEN_G128];
  float scale;
} xv_qwen_fp8_block;

/* Requires an enabled EVU context; call once before the quantization loop. */
static inline int xv_qwen_fp8_supported(void) {
  const uint64_t caps = XV_CSR_READ(XV_EVCAP);
  const uint64_t required = XV_CAP_GATHER_IMM | XV_CAP_RETURNED_VL |
      XV_CAP_RVV_MATH | XV_CAP_LOW_PRECISION | XV_CAP_CVT_BF16;
  return (caps & 255) == 2 && (caps & required) == required &&
      XV_CSR_READ(XV_EVLENB) >= 512 && xv_setvli(XV_QWEN_G128, 0x10) == XV_QWEN_G128;
}

/* Read 128 contiguous finite BF16 values. Return the E4M3FN codes in v8
 * (byte i = input i) and their FP32 scale in v5[0]. The caller owns this
 * pair until its next encode or another user of v5/v8 in the same context.
 * Consumers can issue dependent EVU instructions immediately. Use store()
 * below to give the pair an independent lifetime in caller-owned memory.
 *
 * ABI 2, LMUL=1, e32 VL=128 on return. Clobbers v1..v14, v30..v31,
 * vector configuration and accrued EVU FP flags. The EVU rounds FP32
 * divisions and its saturating E4M3FN conversion to nearest, ties to even.
 * v1 input, v2 expanded input, v3 magnitudes, v4 maximum, v5 scale,
 * v6 broadcast scale, v7 normalized values, v8 codes. v9..v14 handle
 * zero selection. v30 holds +0 and v31 initially holds 448, both in lane 0.
 */
static inline void xv_qwen_fp8_quantize_g128(const uint16_t input[XV_QWEN_G128]) {
  static const uint32_t zero = 0, one_bit = 1, one_fp32 = 0x3f800000;
  static const float max_e4m3 = 448.0f;
  xv_setvli(XV_QWEN_G128, 8);
  XV_LOAD(1, input, 1);
  xv_setvli(XV_QWEN_G128, 0x10);
  XV_LOAD_E0(30, &zero);
  XV_LOAD_E0(31, &max_e4m3);
  XV_CVT_F32_BF16(2, 1);
  XV_FABS(3, 2, 2);
  XV_FREDUCE_MAX(4, 30, 3, 2);
  XV_FDIV_E0(5, 31, 4);                  /* scale = amax / 448 */

  /* The least positive BF16 is 2^-133. Even that divided by 448
   * rounds to 146 units of 2^-149, so a nonzero block has nonzero scale.
   * Treat positive FP32 magnitude bits as unsigned integers. Reducing to
   * VL=1 makes these regular integer operations scalar EVU operations. */
  xv_setvli(1, 0x10);
  XV_LOAD_E0(9, &one_bit);
  XV_LOAD_E0(10, &one_fp32);
  XV_BINARY(0x25, 11, 9, 4, 2);          /* minu(amax bits, 1) */
  XV_BINARY(0x02, 12, 9, 11, 2);         /* 0xffffffff if all-zero */
  XV_BINARY(0x03, 13, 10, 12, 2);        /* fallback 1.0 bits or 0 */
  XV_BINARY(0x04, 5, 13, 5, 2);          /* choose scale */
  XV_BINARY(0x02, 12, 11, 30, 2);        /* 0xffffffff if nonzero */

  xv_setvli(XV_QWEN_G128, 0x10);
  XV_BROADCAST(14, 12, 2);
  XV_BINARY(0x03, 2, 14, 2, 2);          /* all-zero block emits +0 */
  XV_BROADCAST(6, 5, 2);
  XV_FDIV(7, 6, 2, 2);                  /* each input / published scale */
  XV_CVT_E4M3_F32(8, 7);
}

/* Enqueue an independent copy of the live register pair. The EVU orders
 * reads of v5/v8 against the next encode. Readers outside the EVU must
 * wait for EVU_SYNC before accessing out. Clobbers VL/VTYPE (e8/m1). */
static inline void xv_qwen_fp8_enqueue_store_g128(xv_qwen_fp8_block *out) {
  xv_setvli(XV_QWEN_G128, 0x10);
  XV_STORE_E0(5, &out->scale);
  xv_setvli(XV_QWEN_G128, 0);
  XV_STORE(8, out->codes, 0);
}

/* Materialize the pair for a CPU reader before returning. */
static inline void xv_qwen_fp8_store_g128(xv_qwen_fp8_block *out) {
  xv_qwen_fp8_enqueue_store_g128(out);
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

#endif
