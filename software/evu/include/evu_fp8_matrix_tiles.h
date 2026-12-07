#ifndef XSAI_EVU_FP8_MATRIX_TILES_H
#define XSAI_EVU_FP8_MATRIX_TILES_H

#include "r4_close_projection.h"

typedef struct {
  xv_qwen_activation_row activation[XV_MATRIX_ROWS];
  float partial[XV_MATRIX_ROWS][XV_MATRIX_COLUMNS] __attribute__((aligned(64)));
} xv_fp8_matrix_tile_scratch;

static inline void xv_fp8_matrix_encode_rows(const uint16_t *input, size_t input_stride,
                                            xv_fp8_matrix_tile_scratch *scratch) {
  for (unsigned r = 0; r < XV_MATRIX_ROWS; ++r) {
    xv_qwen_fp8_quantize_g128(input + r * input_stride);
    xv_qwen_fp8_enqueue_store_g128(&scratch->activation[r].block);
  }
  xv_projection_sync();
  const uint8_t *a = scratch->activation[0].block.codes;
  __asm__ volatile ("mfence\n mla tr0,(%0),%2\n mla tr2,(%1),%2"
                    :: "r"(a), "r"(a + XV_MATRIX_TILE_K),
                       "r"((uintptr_t)sizeof(scratch->activation[0])) : "memory");
}

static inline void xv_fp8_matrix_compute_tile(const uint8_t *weight) {
  __asm__ volatile ("msyncregreset sync0\n mzero acc0\n"
                    "mlb tr1,(%0),%2\n mmacc acc0,tr1,tr0\n"
                    "mlb tr1,(%1),%2\n mmacc acc0,tr1,tr2"
                    :: "r"(weight), "r"(weight + XV_MATRIX_TILE_K),
                       "r"((uintptr_t)XV_QWEN_G128) : "memory");
}

static inline void xv_fp8_matrix_publish_tile(xv_fp8_matrix_tile_scratch *scratch) {
  __asm__ volatile ("msc acc0,(%0),%1\n mrelease sync0\n macquire sync0,%2\n fence rw,rw"
                    :: "r"(scratch->partial), "r"((uintptr_t)(XV_MATRIX_COLUMNS * sizeof(float))),
                       "r"((uintptr_t)1) : "memory");
}

static inline void xv_fp8_matrix_accumulate_tile(const xv_fp8_matrix_tile_scratch *scratch,
                                                 const uint32_t *weight_scale, unsigned group,
                                                 size_t output_stride, float *sum) {
  xv_setvli(XV_MATRIX_COLUMNS, 0x10);
  XV_LOAD_E0(16, weight_scale);
  for (unsigned r = 0; r < XV_MATRIX_ROWS; ++r) {
    XV_LOAD(17, scratch->partial[r], 2);
    XV_LOAD_E0(18, &scratch->activation[r].block.scale);
    XV_FMUL_SCALAR(19, 18, 17);
    XV_FMUL_SCALAR(20, 16, 19);
    if (group) {
      XV_LOAD(21, sum + r * output_stride, 2);
      XV_FADD(20, 21, 20, 2);
    }
    XV_STORE(20, sum + r * output_stride, 2);
  }
  xv_projection_sync();
}

static inline void xv_fp8_matrix_write_bf16(const float *sum, uint16_t *output, size_t stride) {
  for (unsigned r = 0; r < XV_MATRIX_ROWS; ++r) {
    xv_setvli(XV_MATRIX_COLUMNS, 0x10);
    XV_LOAD(20, sum + r * stride, 2);
    XV_CVT_BF16_F32(22, 20);
    xv_setvli(XV_MATRIX_COLUMNS, 8);
    XV_STORE(22, output + r * stride, 1);
  }
  xv_projection_sync();
}

/* Full 8-row x 128-column tiles. The caller owns the matrix context
 * (sync0/tr0/tr1/tr2/acc0), EVU and private scratch. Weights are laid out as
 * [tile][K group][128 columns][128 codes], and scales as [tile][K group].
 * Input BF16, output FP32 sums and rounded BF16 outputs are distinct row-major
 * arrays; strides count elements. Padding after the last column stays intact.
 * Each K group encodes all eight input rows once, then shares tr0/tr2 across
 * all column tiles. CUTE holds the next dot in acc0 until the EVU has drained
 * the previous tile's epilogue. Exactly one 4 KiB raw partial lives in memory. */
static inline int xv_project_fp8_matrix_tiles(unsigned tiles, unsigned k,
                                              const uint16_t *input, size_t input_stride,
                                              const uint8_t *weight, const uint32_t *weight_scales,
                                              float *sum, uint16_t *output, size_t output_stride,
                                              xv_fp8_matrix_tile_scratch *scratch) {
  if (!tiles || !k || k % XV_QWEN_G128 || input_stride < k ||
      output_stride < (size_t)tiles * XV_MATRIX_COLUMNS ||
      !input || !weight || !weight_scales || !sum || !output || !scratch ||
      !xv_qwen_fp8_supported()) return -1;
  unsigned groups = k / XV_QWEN_G128;
  size_t weight_tile_bytes = (size_t)k * XV_MATRIX_COLUMNS;
  xv_qwen_fp8_matrix_configure();
  __asm__ volatile ("msetcfg mcfg2,%0" :: "r"((uintptr_t)8) : "memory");
  for (unsigned g = 0; g < groups; ++g) {
    xv_fp8_matrix_encode_rows(input + g * XV_QWEN_G128, input_stride, scratch);
    const uint8_t *w = weight + (size_t)g * XV_QWEN_G128 * XV_MATRIX_COLUMNS;
    xv_fp8_matrix_compute_tile(w);
    xv_fp8_matrix_publish_tile(scratch);
    for (unsigned t = 1; t < tiles; ++t) {
      xv_fp8_matrix_compute_tile(w + t * weight_tile_bytes);
      size_t prev = t - 1;
      xv_fp8_matrix_accumulate_tile(scratch, weight_scales + prev * groups + g,
                                    g, output_stride, sum + prev * XV_MATRIX_COLUMNS);
      xv_fp8_matrix_publish_tile(scratch);
    }
    size_t last = tiles - 1;
    xv_fp8_matrix_accumulate_tile(scratch, weight_scales + last * groups + g,
                                  g, output_stride, sum + last * XV_MATRIX_COLUMNS);
  }
  for (size_t t = 0; t < tiles; ++t) {
    size_t column = t * XV_MATRIX_COLUMNS;
    xv_fp8_matrix_write_bf16(sum + column, output + column, output_stride);
  }
  return 0;
}
#endif
