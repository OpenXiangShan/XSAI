#ifndef XSAI_EVU_QWEN_FP8_MATRIX_H
#define XSAI_EVU_QWEN_FP8_MATRIX_H

#include "evu_qwen_fp8.h"

/* DefaultExternalVectorMatrixConfig: full N=128, eight M rows and 64 B
 * per physical K row. Each activation row contains codes then its own FP32
 * scale. Padding keeps both K halves aligned. Weights are [128][128] in
 * output-channel order and partial results are [8][128] FP32. */
enum { XV_MATRIX_ROWS = 8, XV_MATRIX_COLUMNS = 128, XV_MATRIX_TILE_K = 64 };
typedef struct __attribute__((aligned(64))) { xv_qwen_fp8_block block; } xv_qwen_activation_row;

static inline void xv_qwen_fp8_matrix_configure(void) {
  const unsigned raw_e4m3 = 8, fp32 = 12;
  __asm__ volatile (
    "msetcfg mcfg0, %0\n msetcfg mcfg1, %0\n msetcfg mcfg4, %1\n"
    "msettilemi 8\n msettileni 128\n msettileki 64\n"
    :: "r"(raw_e4m3), "r"(fp32) : "memory");
}

/* Drain the EVU row stores with EVU_SYNC before their first matrix use.
 * mfence publishes these completed writes to the matrix loader. mrelease/macquire makes
 * all result stores visible before a scalar or EVU epilogue. Uses sync0,
 * tr0, tr1 and acc0 exclusively until return. */
static inline void xv_qwen_fp8_matrix_dot_g128(const xv_qwen_activation_row *rows,
                                               const uint8_t *weights, float *partial) {
  const uint8_t *a = rows[0].block.codes;
  const uintptr_t a_stride = sizeof(*rows), b_stride = XV_QWEN_G128, one = 1;
  __asm__ volatile (
    "mfence\n msyncregreset sync0\n mzero acc0\n"
    "mla tr0, (%[a]), %[as]\n mlb tr1, (%[b]), %[bs]\n mmacc acc0, tr1, tr0\n"
    "mla tr0, (%[a2]), %[as]\n mlb tr1, (%[b2]), %[bs]\n mmacc acc0, tr1, tr0\n"
    "msc acc0, (%[c]), %[cs]\n mrelease sync0\n macquire sync0, %[one]\n fence rw,rw\n"
    :: [a]"r"(a), [b]"r"(weights), [a2]"r"(a + XV_MATRIX_TILE_K), [b2]"r"(weights + XV_MATRIX_TILE_K),
       [c]"r"(partial), [cs]"r"((uintptr_t)(XV_MATRIX_COLUMNS * sizeof(float))),
       [as]"r"(a_stride), [bs]"r"(b_stride), [one]"r"(one)
    : "memory");
}

#endif
