#include <klib.h>
#include <stdint.h>
#include "evu_qwen_fp8_matrix.h"
#include "fp8_matrix_samples.h"

enum { GROUPS = 2, PROJECTIONS = 3, ROWS = XV_MATRIX_ROWS, COLUMNS = XV_MATRIX_COLUMNS,
       OUTPUTS = PROJECTIONS * ROWS * COLUMNS };
static xv_qwen_activation_row activation[GROUPS][ROWS];
static float dots[GROUPS][PROJECTIONS][ROWS][COLUMNS] __attribute__((aligned(64)));
static float outputs[OUTPUTS] __attribute__((aligned(64)));
static uint32_t baseline[OUTPUTS];

static inline uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static inline uint32_t bits(float f) {
  union { float f; uint32_t u; } value = {.f = f};
  return value.u;
}

static inline float from_bits(uint32_t u) {
  union { float f; uint32_t u; } value = {.u = u};
  return value.f;
}


static int beyond_bound(float actual, uint32_t expected, uint32_t bound) {
  const float error = __builtin_fabsf(actual - from_bits(expected));
  return !(error <= from_bits(bound));
}

static int run(int shared, int sample) {
  uint64_t activation_cycles = 0, matrix_cycles = 0;
  __asm__ volatile ("fence rw,rw" ::: "memory");
  const uint64_t start = cycle();
  xv_qwen_fp8_matrix_configure();
  for (unsigned g = 0; g < GROUPS; ++g) {
    for (unsigned p = 0; p < PROJECTIONS; ++p) {
      if (!shared || p == 0) {
        const uint64_t before = cycle();
        for (unsigned r = 0; r < ROWS; ++r) {
          xv_qwen_fp8_quantize_g128(input_bf16 + (g * ROWS + r) * XV_QWEN_G128);
          xv_qwen_fp8_enqueue_store_g128(&activation[g][r].block);
        }
        EVU_SYNC();
        activation_cycles += cycle() - before;
      }
      const uint64_t handoff = cycle();
      xv_qwen_fp8_matrix_dot_g128(activation[g], weights + (g * PROJECTIONS + p) * COLUMNS * XV_QWEN_G128,
                                  dots[g][p][0]);
      matrix_cycles += cycle() - handoff;
    }
  }
  xv_setvli(COLUMNS, 0x10);
  for (unsigned p = 0; p < PROJECTIONS; ++p) {
    XV_LOAD_E0(14, weight_scales + p);
    XV_LOAD_E0(15, weight_scales + PROJECTIONS + p);
    for (unsigned r = 0; r < ROWS; ++r) {
      XV_LOAD(16, dots[0][p][r], 2); XV_LOAD(17, dots[1][p][r], 2);
      XV_LOAD_E0(18, &activation[0][r].block.scale);
      XV_LOAD_E0(19, &activation[1][r].block.scale);
      XV_FMUL_SCALAR(20, 18, 16); XV_FMUL_SCALAR(21, 19, 17);
      XV_FMUL_SCALAR(22, 14, 20); XV_FMUL_SCALAR(23, 15, 21);
      XV_FADD(24, 22, 23, 2);
      XV_STORE(24, outputs + (p * ROWS + r) * COLUMNS, 2);
    }
  }
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
  const uint64_t elapsed = cycle() - start;
  int errors = 0, raw_bit_differences = 0, scaled_bit_differences = 0;
  for (unsigned g = 0; g < GROUPS; ++g) {
    for (unsigned r = 0; r < ROWS; ++r) {
      errors += bits(activation[g][r].block.scale) != activation_scales[g * ROWS + r];
      for (unsigned k = 0; k < XV_QWEN_G128; ++k)
        errors += activation[g][r].block.codes[k] != expected_codes[(g * ROWS + r) * XV_QWEN_G128 + k];
    }
    for (unsigned p = 0; p < PROJECTIONS; ++p)
      for (unsigned r = 0; r < ROWS; ++r)
        for (unsigned n = 0; n < COLUMNS; ++n) {
          const unsigned i = ((g * PROJECTIONS + p) * ROWS + r) * COLUMNS + n;
          const float value = dots[g][p][r][n];
          raw_bit_differences += bits(value) != expected_dots[i];
          errors += beyond_bound(value, expected_dots[i], dot_bounds[i]);
        }
  }
  for (unsigned i = 0; i < OUTPUTS; ++i) {
    const float value = outputs[i];
    scaled_bit_differences += bits(value) != expected_outputs[i];
    errors += beyond_bound(value, expected_outputs[i], output_bounds[i]);
    if (shared) {
      errors += bits(value) != baseline[i];
    } else {
      baseline[i] = bits(value);
    }
  }
  printf("[MATRIX] sample=%d shared=%d outputs=3072 cycles=%lu encode_store=%lu matrix=%lu errors=%d raw_diff=%d scaled_diff=%d\n",
         sample, shared, (unsigned long)elapsed, (unsigned long)activation_cycles, (unsigned long)matrix_cycles, errors,
         raw_bit_differences, scaled_bit_differences);
  return errors;
}

static int matrix_main(void) __attribute__((used, noinline));
static int matrix_main(void) {
  if (!xv_qwen_fp8_supported()) return 1;
  int errors = run(0, -1);
  errors += run(1, -1);
  errors += run(0, 0);
  errors += run(1, 0);
  errors += run(1, 1);
  errors += run(0, 1);
  if (errors) return 1;
  printf("[MATRIX] PASS\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2002200\n csrs mstatus, t0\n li t0, 9\n csrw 0xbc8, t0\n tail matrix_main");
}
