#include <klib.h>
#include "evu_native_arithmetic.h"

#define ALIGN __attribute__((aligned(64)))
#include "hidden_norm_samples.h"

enum { WIDTH = 1024, TILE = 128 };
static const float constants[4] ALIGN = {0, 1.0f / WIDTH, 1.e-6f, 1};
static uint16_t output[WIDTH] ALIGN, baseline[WIDTH] ALIGN;

static uint64_t cycles(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static uint64_t measure(const uint16_t *x, const uint16_t *gamma, unsigned native) {
  drain();
  uint64_t start = cycles();
  xv_setvli(TILE, 0x10);
  XV_LOAD_E0(16, constants); XV_LOAD_E0(17, constants + 1);
  XV_LOAD_E0(18, constants + 2); XV_LOAD_E0(19, constants + 3);
  for (unsigned offset = 0; offset < WIDTH; offset += TILE) {
    xv_setvli(TILE, 8); XV_LOAD(1, x + offset, 1);
    xv_setvli(TILE, 0x10); XV_CVT_F32_BF16(3, 1); XV_FMUL(4, 3, 3, 2);
    XV_FREDUCE_SUM(16, 16, 4, 2);
  }
  XV_FMUL_E0(6, 17, 16); XV_FADD_E0(7, 18, 6);
  XV_FSQRT_E0(8, 7); XV_FDIV_E0(9, 8, 19);
  XV_BROADCAST(10, 9, 2);
  for (unsigned offset = 0; offset < WIDTH; offset += TILE) {
    xv_setvli(TILE, 8); XV_LOAD(1, x + offset, 1); XV_LOAD(2, gamma + offset, 1);
    xv_setvli(TILE, 0x10); XV_CVT_F32_BF16(3, 1); XV_FMUL(11, 3, 10, 2);
    XV_CVT_BF16_F32(12, 11);
    if (native) {
      XV_BF16_MUL(13, 12, 2);
    } else {
      XV_CVT_F32_BF16(20, 12); XV_CVT_F32_BF16(21, 2);
      XV_FMUL(22, 20, 21, 2); XV_CVT_BF16_F32(13, 22);
    }
    xv_setvli(TILE, 8); XV_STORE(13, output + offset, 1);
  }
  drain();
  return cycles() - start;
}

static unsigned ordered(uint16_t x) {
  return x & 0x8000 ? 0x8000 - (x & 0x7fff) : 0x8000 + x;
}

static unsigned check_row(const char *name, const uint16_t *x, const uint16_t *gamma,
                          const uint16_t *expected) {
  unsigned errors = 0;
  for (unsigned sample = 0; sample < 3; ++sample) {
    for (unsigned index = 0; index < 2; ++index) {
      unsigned path = index ^ (sample & 1);
      uint64_t elapsed = measure(x, gamma, path);
      unsigned changed = 0, max_ulp = 0, mismatches = 0;
      for (unsigned i = 0; i < WIDTH; ++i) {
        if (!sample && !index) baseline[i] = output[i];
        mismatches += baseline[i] != output[i];
        unsigned a = ordered(output[i]), b = ordered(expected[i]);
        unsigned diff = a >= b ? a - b : b - a;
        changed += diff != 0;
        if (diff > max_ulp) max_ulp = diff;
      }
      errors += mismatches + (max_ulp > 2);
      printf("[HIDDEN-NORM] row=%s path=%u sample=%u cycles=%lu different_from_model=%u "
             "max_bf16_ulp=%u path_mismatches=%u\n", name, path, sample, (unsigned long)elapsed,
             changed, max_ulp, mismatches);
    }
  }
  return errors;
}

__attribute__((used, noinline)) static int norm_main(void) {
  uint64_t caps = XV_CAP_BF16_ARITH | XV_CAP_CVT_BF16 | XV_CAP_GATHER_IMM;
  if ((XV_CSR_READ(XV_EVCAP) & caps) != caps) return 1;
  unsigned errors = check_row("input", input_x, input_gamma, input_expected);
  errors += check_row("post", post_x, post_gamma, post_expected);
  errors += check_row("final", final_x, final_gamma, final_expected);
  printf("[HIDDEN-NORM] %s rows=3 width=1024 errors=%u\n", errors ? "FAIL" : "PASS", errors);
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail norm_main");
}
