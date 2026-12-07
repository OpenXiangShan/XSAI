#ifndef XSAI_EVU_QWEN_ROPE_H
#define XSAI_EVU_QWEN_ROPE_H

#include "evu_csr.h"

/* Qwen3 split-half RoPE for 128 BF16 channels. The second 64 frequencies
 * repeat the first 64. Supply the BF16 tables for this token position.
 * The caller owns the EVU context and the buffers through the final fence.
 * The tables in v1..v3 can serve every Q/K head at this position. */
static inline int xv_qwen_rope128_supported(void) {
  const uint64_t caps = XV_CSR_READ(XV_EVCAP);
  const uint64_t required = XV_CAP_BF16_ARITH | XV_CAP_GATHER_IMM | XV_CAP_RETURNED_VL;
  return (caps & 255) == 2 && (caps & required) == required && xv_setvli(64, 0x10) == 64;
}

static inline void xv_qwen_rope128_prepare(const uint16_t cos64[64], const uint16_t sin64[64]) {
  static const uint32_t sign_bit = 0x8000;
  xv_setvli(1, 0x10);
  XV_LOAD_E0(4, &sign_bit);
  xv_setvli(64, 0x08);
  XV_LOAD(1, cos64, 1);
  XV_LOAD(2, sin64, 1);
  XV_BROADCAST(5, 4, 1);
  XV_BINARY(0x05, 3, 5, 2, 1);  /* sin with its BF16 sign toggled */
}

/* Enqueue one head, including both output stores. in and out must be
 * disjoint, and outputs of queued heads must not overlap. Clobbers v4..v11,
 * VL/VTYPE and accrued flags. Products and sums each round once to BF16. */
static inline void xv_qwen_rope128_head(const uint16_t in[128], uint16_t out[128]) {
  xv_setvli(64, 0x08);
  XV_LOAD(4, in, 1);
  XV_LOAD(5, in + 64, 1);
  xv_setvli(64, 0x10);
  XV_BF16_MUL(6, 1, 4);
  XV_BF16_MUL(7, 3, 5);
  XV_BF16_MUL(8, 1, 5);
  XV_BF16_MUL(9, 2, 4);
  XV_BF16_ADD(10, 7, 6);
  XV_BF16_ADD(11, 9, 8);
  xv_setvli(64, 0x08);
  XV_STORE(10, out, 1);
  XV_STORE(11, out + 64, 1);
}

#endif
