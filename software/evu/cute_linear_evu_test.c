#include <klib.h>
#include <stdint.h>
#include "evu_qwen_fp8_matrix.h"

#define ALIGN __attribute__((aligned(64)))
#include "cute_linear_samples.h"

enum { ROWS = XV_MATRIX_ROWS, COLS = XV_MATRIX_COLUMNS, G = XV_QWEN_G128 };
static xv_qwen_activation_row activations[LINEAR_GROUPS][ROWS];
static float partial[ROWS][COLS] ALIGN;
static float sum[LINEAR_PROJ][ROWS][COLS] ALIGN;
static uint16_t output[LINEAR_PROJ][ROWS][COLS] ALIGN;

static inline uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static float from_bits(uint32_t u) {
  union { uint32_t u; float f; } value = {.u = u};
  return value.f;
}

static uint32_t bits(float f) {
  union { uint32_t u; float f; } value = {.f = f};
  return value.u;
}

static void epilogue(unsigned g, unsigned p) {
  xv_setvli(COLS, 0x10);
  XV_LOAD_E0(16, ws + g * LINEAR_PROJ + p);
  for (unsigned r = 0; r < ROWS; ++r) {
    xv_setvli(COLS, 0x10);
    XV_LOAD(17, partial[r], 2);
    XV_LOAD_E0(18, &activations[g][r].block.scale);
    XV_FMUL_SCALAR(19, 18, 17);
    XV_FMUL_SCALAR(20, 16, 19);
    if (g) {
      XV_LOAD(21, sum[p][r], 2);
      XV_FADD(20, 21, 20, 2);
    }
    XV_STORE(20, sum[p][r], 2);
    if (g + 1 == LINEAR_GROUPS) {
      XV_CVT_BF16_F32(22, 20);
      xv_setvli(COLS, 8);
      XV_STORE(22, output[p][r], 1);
    }
  }
  drain();
}

static int run(int sample) {
  uint64_t encode_ticks = 0, matrix_ticks = 0, epilogue_ticks = 0;
  drain();
  const uint64_t start = cycle();
  xv_qwen_fp8_matrix_configure();
  for (unsigned g = 0; g < LINEAR_GROUPS; ++g) {
    const uint64_t encode_start = cycle();
    for (unsigned r = 0; r < ROWS; ++r) {
      xv_qwen_fp8_quantize_g128(model_input + (r * LINEAR_GROUPS + g) * G);
      xv_qwen_fp8_enqueue_store_g128(&activations[g][r].block);
    }
    drain();
    encode_ticks += cycle() - encode_start;
    for (unsigned p = 0; p < LINEAR_PROJ; ++p) {
      const uint64_t matrix_start = cycle();
      xv_qwen_fp8_matrix_dot_g128(activations[g], weight + (g * LINEAR_PROJ + p) * COLS * G,
                                  partial[0]);
      const uint64_t matrix_end = cycle();
      matrix_ticks += matrix_end - matrix_start;
      epilogue(g, p);
      epilogue_ticks += cycle() - matrix_end;
    }
  }
  const uint64_t elapsed = cycle() - start;
  unsigned errors = 0;
  for (unsigned p = 0; p < LINEAR_PROJ; ++p)
    for (unsigned r = 0; r < ROWS; ++r)
      for (unsigned n = 0; n < COLS; ++n) {
        const unsigned i = (p * ROWS + r) * COLS + n;
        const float v = sum[p][r][n];
        errors += !(__builtin_fabsf(v - from_bits(ref[i])) <= from_bits(bound[i]));
        const uint32_t word = bits(v);
        errors += output[p][r][n] != (uint16_t)((word + 0x7fff + ((word >> 16) & 1)) >> 16);
      }
  for (unsigned g = 0; g < LINEAR_GROUPS; ++g)
    for (unsigned r = 0; r < ROWS; ++r) {
      errors += bits(activations[g][r].block.scale) != sx_ref[g * ROWS + r];
      for (unsigned k = 0; k < G; ++k)
        errors += activations[g][r].block.codes[k] != code_ref[(g * ROWS + r) * G + k];
    }
  printf("[CUTE-LINEAR] op=%s sample=%d k=%d projections=%d total=%lu encode=%lu matrix=%lu "
         "epilogue=%lu errors=%u\n", LINEAR_OP, sample, LINEAR_GROUPS*G, LINEAR_PROJ,
         elapsed, encode_ticks, matrix_ticks, epilogue_ticks, errors);
  return errors != 0;
}

__attribute__((used, noinline)) static int linear_main(void) {
  if (!xv_qwen_fp8_supported()) return 1;
  int errors = 0;
  for (int sample = -1; sample < 2; ++sample) errors += run(sample);
  printf("[CUTE-LINEAR] %s op=%s mmacc_per_run=%d\n", errors ? "FAIL" : "PASS",
         LINEAR_OP, LINEAR_GROUPS * LINEAR_PROJ * 2);
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\n csrs mstatus,t0\n li t0,9\n csrw 0xbc8,t0\n tail linear_main");
}
