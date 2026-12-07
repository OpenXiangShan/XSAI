/* Exact G128 blocks make the expected result independent of MMA reduction order. */
#include <klib.h>
#include "evu_fp8_matrix_tiles.h"

enum { N = 256, K = 256, INPUT_STRIDE = 264, OUTPUT_STRIDE = 264 };
static uint16_t inputs[8][INPUT_STRIDE] __attribute__((aligned(64)));
static uint8_t weights[2][2][128][128] __attribute__((aligned(64)));
static const uint32_t scales[2][2] __attribute__((aligned(64))) = {
  {0x3f800000, 0x40000000}, {0x40000000, 0x3f800000}
};
static uint16_t outputs[8][OUTPUT_STRIDE] __attribute__((aligned(64)));
static float sums[8][OUTPUT_STRIDE] __attribute__((aligned(64)));
static xv_fp8_matrix_tile_scratch scratch;

static unsigned run_case(unsigned tiles) {
  for (unsigned r = 0; r < 8; ++r)
    for (unsigned c = 0; c < OUTPUT_STRIDE; ++c) {
      sums[r][c] = -17.0f;
      outputs[r][c] = 0x5a5a;
    }
  XV_CSR_WRITE(XV_EFFLAGS, 0);
  int status = xv_project_fp8_matrix_tiles(tiles, K, &inputs[0][0], INPUT_STRIDE, &weights[0][0][0][0],
                                           &scales[0][0], &sums[0][0], &outputs[0][0], OUTPUT_STRIDE,
                                           &scratch);
  unsigned errors = status != 0 || XV_CSR_READ(XV_EFFLAGS) != 0;
  for (unsigned r = 0; r < 8; ++r) {
    for (unsigned c = 0; c < OUTPUT_STRIDE; ++c) {
      float expected = -17.0f;
      unsigned bf = 0x5a5a;
      if (c < tiles * 128) {
        /* Activation is +448 in group 0 and -224 in group 1. Scales are
         * therefore exactly 1 and 1/2. The E4M3FN weights are ±1.
         * Tile 0: 448 - 2*224 = 0. Tile 1: 2*448 - 224 = 672. */
        expected = c < 128 ? 0.0f : (((c + r) & 1) ? -672.0f : 672.0f);
        uint32_t bits;
        __builtin_memcpy(&bits, &expected, sizeof(bits));
        bf = bits >> 16;
      }
      errors += sums[r][c] != expected || outputs[r][c] != bf;
    }
  }
  return errors;
}

__attribute__((used,noinline)) static int run(void) {
  for (unsigned r = 0; r < 8; ++r) {
    inputs[r][0] = (r & 1) ? 0xc3e0 : 0x43e0;
    inputs[r][128] = (r & 1) ? 0x4360 : 0xc360;
  }
  for (unsigned p = 0; p < 2; ++p)
    for (unsigned g = 0; g < 2; ++g)
      for (unsigned c = 0; c < 128; ++c)
        weights[p][g][c][0] = (c & 1) ? 0xb8 : 0x38;
  unsigned errors = run_case(1);
  errors += run_case(2);
  errors += xv_project_fp8_matrix_tiles(2, K, &inputs[0][0], INPUT_STRIDE, &weights[0][0][0][0],
                                        &scales[0][0], &sums[0][0], &outputs[0][0], N-1, &scratch) != -1;
  printf("[FP8-TILES] outputs=3072 padded_stride=%u errors=%u %s\n", OUTPUT_STRIDE, errors, errors ? "FAIL" : "PASS");
  return errors != 0;
}
__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\n csrs mstatus,t0\n li t0,9\n csrw 0xbc8,t0\n tail run");
}
