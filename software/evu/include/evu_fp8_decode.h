#ifndef EVU_FP8_DECODE_H
#define EVU_FP8_DECODE_H

#include "r4_close_projection.h"

/* The caller specializes columns to 1, 2 or 4. v8 holds the live encoded
 * activation, v30[0] is +0, v20 holds one raw FP32 sum per output column.
 * The three phases keep independent column chains in separate registers. */
static inline __attribute__((always_inline)) void
xv_fp8_decode_batch(unsigned columns, unsigned c, const uint8_t *w) {
  xv_setvli(128, 0);
  XV_LOAD(1, w, 0);
  if (columns >= 2) XV_LOAD(2, w + 128, 0);
  if (columns == 4) {
    XV_LOAD(3, w + 256, 0);
    XV_LOAD(4, w + 384, 0);
  }

  xv_setvli(128, 0x10);
  XV_MUL_F32_E4M3(9, 8, 1);
  if (columns >= 2) XV_MUL_F32_E4M3(10, 8, 2);
  if (columns == 4) {
    XV_MUL_F32_E4M3(11, 8, 3);
    XV_MUL_F32_E4M3(12, 8, 4);
  }
  XV_FREDUCE_SUM(16, 30, 9, 2);
  if (columns >= 2) XV_FREDUCE_SUM(17, 30, 10, 2);
  if (columns == 4) {
    XV_FREDUCE_SUM(18, 30, 11, 2);
    XV_FREDUCE_SUM(19, 30, 12, 2);
  }

  xv_setvli(c + 1, 0x10);
  XV_SLIDEUP(20, c, 16, 2);
  if (columns >= 2) {
    xv_setvli(c + 2, 0x10);
    XV_SLIDEUP(20, c + 1, 17, 2);
  }
  if (columns == 4) {
    xv_setvli(c + 3, 0x10);
    XV_SLIDEUP(20, c + 2, 18, 2);
    xv_setvli(c + 4, 0x10);
    XV_SLIDEUP(20, c + 3, 19, 2);
  }
}

/* One BF16 row, finite G128 inputs, 1 <= n <= 128, groups >= 1.
 * Register v22 carries the FP32 sum across groups. Quantization clobbers
 * v1..v14 and v30..v31. Keep the published FP32 multiplication/addition
 * sequence per lane, then round to BF16 before the optional BF16 add. */
static inline __attribute__((always_inline)) void
xv_project_fp8_decode(unsigned width, unsigned n, unsigned groups, const uint16_t *input,
                      const uint8_t *weight, const uint32_t *weight_scales,
                      const uint16_t *residual, uint16_t *output) {
  for (unsigned g = 0; g < groups; ++g) {
    xv_qwen_fp8_quantize_g128(input + g * 128);
    const uint8_t *w = weight + g * (128 * 128);
    unsigned c = 0;
    if (width == 4)
      for (; c + 4 <= n; c += 4)
        xv_fp8_decode_batch(4, c, w + c * 128);
    if (width >= 2)
      for (; c + 2 <= n; c += 2)
        xv_fp8_decode_batch(2, c, w + c * 128);
    for (; c < n; ++c)
      xv_fp8_decode_batch(1, c, w + c * 128);

    xv_setvli(n, 0x10);
    XV_LOAD_E0(21, weight_scales + g);
    XV_FMUL_SCALAR(20, 5, 20);
    XV_FMUL_SCALAR(20, 21, 20);
    if (g) {
      XV_FADD(22, 22, 20, 2);
    } else {
      XV_BINARY(0x04, 22, 20, 20, 2);
    }
  }
  XV_CVT_BF16_F32(4, 22);
  xv_setvli(n, 8);
  if (residual) {
    XV_LOAD(3, residual, 1);
    xv_setvli(n, 0x10);
    XV_BF16_ADD(5, 3, 4);
    xv_setvli(n, 8);
    XV_STORE(5, output, 1);
  } else {
    XV_STORE(4, output, 1);
  }
  xv_projection_sync();
}
#endif
