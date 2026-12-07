#ifndef R4_CLOSE_PROJECTION_H
#define R4_CLOSE_PROJECTION_H

#include "evu_qwen_fp8_matrix.h"

enum xv_projection_route { XV_EXPANDED, XV_PACKED, XV_CUTE };

/* One group-major weight tile: [groups][128 output channels][128 K],
 * with one FP32 inverse weight scale per group shared by all 128 channels.
 * Input and output are row-major BF16. Each stride counts BF16 elements.
 * A residual, when supplied, uses the output stride. The accumulating row
 * stays FP32 across groups; BF16 rounding precedes the optional BF16 add.
 * The caller owns the entire EVU context and matrix sync0/tr0/tr1/acc0.
 * Input BF16 values and E4M3FN weights are finite. Scratch is private per
 * active call. Initialize activation to zero at allocation because the
 * matrix path reads all eight A rows. If a later call uses fewer rows,
 * inactive physical results may reflect previously encoded finite rows.
 */
typedef struct {
  xv_qwen_activation_row activation[8];
  float partial[8][128] __attribute__((aligned(64)));
  float sum[8][128] __attribute__((aligned(64)));
} xv_projection_scratch;

static inline void xv_projection_sync(void) {
  EVU_SYNC();
  __asm__ volatile("fence rw,rw" ::: "memory");
}

/* a: packed/expanded activation preserved across quantization of later rows;
 * s: matching scalar scale; t: products reduced and inserted by output column. */
#define XV_PROJ_ROWS(OP) \
  do { \
    OP(0, 16, 24, 7); \
    if (m >= 2) { \
      OP(1, 17, 25, 8); \
    } \
    if (m >= 4) { \
      OP(2, 18, 26, 9); \
      OP(3, 19, 27, 10); \
    } \
    if (m >= 8) { \
      OP(4, 20, 28, 11); \
      OP(5, 21, 29, 12); \
      OP(6, 22, 15, 13); \
      OP(7, 23, 0, 14); \
    } \
  } while (0)

#define XV_PROJ_ENCODE(r, a, s, t) \
  do { \
    xv_qwen_fp8_quantize_g128(input + (r) * input_stride + g * 128); \
    if (route == XV_EXPANDED) { \
      XV_CVT_F32_E4M3(a, 8); \
    } else { \
      xv_setvli(32, 0x10); \
      XV_BINARY(0x04, a, 8, 8, 2); \
    } \
    XV_FMAX_E0(s, 5, 5); \
  } while (0)

#define XV_PROJ_DOT(r, a, s, t) \
  do { \
    xv_setvli(128, 0x10); \
    if (route == XV_EXPANDED) { \
      XV_FMUL(4, a, 1, 2); \
    } else { \
      XV_MUL_F32_E4M3(4, a, 1); \
    } \
    XV_FREDUCE_SUM(5, 30, 4, 2); \
    XV_FMUL_E0(6, s, 5); \
    XV_FMUL_E0(6, 2, 6); \
    xv_setvli(c + 1, 0x10); \
    XV_SLIDEUP(t, c, 6, 2); \
  } while (0)

#define XV_PROJ_FINISH(r, a, s, t) \
  do { \
    xv_setvli(n, 0x10); \
    if (g) { \
      XV_LOAD(3, scratch->sum[r], 2); \
      XV_FADD(t, 3, t, 2); \
    } \
    if (g + 1 != groups) { \
      XV_STORE(t, scratch->sum[r], 2); \
    } else { \
      XV_CVT_BF16_F32(4, t); \
      if (residual) { \
        xv_setvli(n, 8); \
        XV_LOAD(3, residual + (r) * output_stride, 1); \
        xv_setvli(n, 0x10); \
        XV_BF16_ADD(5, 3, 4); \
        xv_setvli(n, 8); \
        XV_STORE(5, output + (r) * output_stride, 1); \
      } else { \
        xv_setvli(n, 8); \
        XV_STORE(4, output + (r) * output_stride, 1); \
      } \
    } \
  } while (0)

#define XV_PROJ_MATRIX_FINISH(r, a, s, t) \
  do { \
    xv_setvli(n, 0x10); \
    XV_LOAD(t, scratch->partial[r], 2); \
    XV_LOAD_E0(3, &scratch->activation[r].block.scale); \
    XV_FMUL_SCALAR(t, 3, t); \
    XV_FMUL_SCALAR(t, 2, t); \
    XV_PROJ_FINISH(r, a, s, t); \
  } while (0)

/* contract: m in {1,2,4,8}, n in [1,128], groups>=1, enabled ABI2 EVU;
 * packed and native BF16 add require their respective feature bits.
 * CUTE requires the matrix-enabled configuration and a prepacked whole tile. */
static inline void xv_project_fp8_tile(enum xv_projection_route route, unsigned m, unsigned n,
                                       unsigned groups, const uint16_t *input, unsigned input_stride,
                                       const uint8_t *weight, const uint32_t *weight_scales,
                                       const uint16_t *residual, uint16_t *output,
                                       unsigned output_stride, xv_projection_scratch *scratch) {
  if (route == XV_CUTE) xv_qwen_fp8_matrix_configure();
  for (unsigned g = 0; g < groups; ++g) {
    const uint8_t *w = weight + g * (128 * 128);
    if (route == XV_CUTE) {
      for (unsigned r = 0; r < m; ++r) {
        xv_qwen_fp8_quantize_g128(input + r * input_stride + g * 128);
        xv_qwen_fp8_enqueue_store_g128(&scratch->activation[r].block);
      }
      xv_projection_sync();
      xv_qwen_fp8_matrix_dot_g128(scratch->activation, w, scratch->partial[0]);
      xv_setvli(n, 0x10);
      XV_LOAD_E0(2, weight_scales + g);
      XV_PROJ_ROWS(XV_PROJ_MATRIX_FINISH);
    } else {
      XV_PROJ_ROWS(XV_PROJ_ENCODE);
      xv_setvli(128, 0x10);
      XV_LOAD_E0(2, weight_scales + g);
      for (unsigned c = 0; c < n; ++c) {
        xv_setvli(128, 0);
        if (route == XV_EXPANDED) {
          XV_LOAD(31, w + c * 128, 0);
          xv_setvli(128, 0x10);
          XV_CVT_F32_E4M3(1, 31);
        } else {
          XV_LOAD(1, w + c * 128, 0);
        }
        XV_PROJ_ROWS(XV_PROJ_DOT);
      }
      XV_PROJ_ROWS(XV_PROJ_FINISH);
    }
    /* Orders FP32 scratch writes before the next group's dependent loads
     * and makes the completed output visible to the caller. */
    xv_projection_sync();
  }
}
#define XV_RAW_ENCODE(r, a, s, t) \
  do { \
    xv_qwen_fp8_quantize_g128(input + (r) * input_stride); \
    XV_STORE_E0(5, &rows[r].block.scale); \
    if (route == XV_EXPANDED) { \
      XV_CVT_F32_E4M3(a, 8); \
    } else { \
      xv_setvli(32, 0x10); \
      XV_BINARY(0x04, a, 8, 8, 2); \
    } \
  } while (0)

#define XV_RAW_DOT(r, a, s, t) \
  do { \
    if (route == XV_EXPANDED) { \
      XV_FMUL(4, a, 1, 2); \
    } else { \
      XV_MUL_F32_E4M3(4, a, 1); \
    } \
    XV_FREDUCE_SUM(5, 30, 4, 2); \
    XV_STORE_E0(5, output + (r) * 128 + c); \
  } while (0)

/* Producer/consumer ABI for one G128: output is 64B-aligned storage for
 * 8x128 raw FP32 dot products. Only [0,m)x[0,n) belongs to the logical tile.
 * CUTE writes the complete physical tile; vector routes write active words.
 * Each activation scale is published in rows[r].block.scale. Input weight
 * scale remains caller-owned. Zero-initialize the rows at allocation.
 * The raw CUTE producer returns immediately after msc/release/acquire/fence.
 */
static inline void xv_project_fp8_raw_g128(enum xv_projection_route route, unsigned m, unsigned n,
                                           const uint16_t *input, unsigned input_stride,
                                           const uint8_t *weight, xv_qwen_activation_row rows[8],
                                           float output[8 * 128]) {
  if (route == XV_CUTE) {
    xv_qwen_fp8_matrix_configure();
    for (unsigned r = 0; r < m; ++r) {
      xv_qwen_fp8_quantize_g128(input + r * input_stride);
      xv_qwen_fp8_enqueue_store_g128(&rows[r].block);
    }
    xv_projection_sync();
    xv_qwen_fp8_matrix_dot_g128(rows, weight, output);
  } else {
    XV_PROJ_ROWS(XV_RAW_ENCODE);
    for (unsigned c = 0; c < n; ++c) {
      xv_setvli(128, 0);
      if (route == XV_EXPANDED) {
        XV_LOAD(31, weight + c * 128, 0);
        xv_setvli(128, 0x10);
        XV_CVT_F32_E4M3(1, 31);
      } else {
        XV_LOAD(1, weight + c * 128, 0);
        xv_setvli(128, 0x10);
      }
      XV_PROJ_ROWS(XV_RAW_DOT);
    }
    xv_projection_sync();
  }
}
#undef XV_RAW_DOT
#undef XV_RAW_ENCODE
#undef XV_PROJ_MATRIX_FINISH
#undef XV_PROJ_FINISH
#undef XV_PROJ_DOT
#undef XV_PROJ_ENCODE
#undef XV_PROJ_ROWS
#endif
