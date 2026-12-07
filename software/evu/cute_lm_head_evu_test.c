#include <klib.h>
#include <stdint.h>
#include "evu_native_arithmetic.h"

#define ALIGN __attribute__((aligned(64)))
#include "cute_lm_head_samples.h"

enum { ROWS = 8, COLS = 128, WIDTH = 1024, TILE_K = 32 };
static float dot[ROWS][COLS] ALIGN;
static uint16_t output[ROWS][COLS] ALIGN;

static inline uint64_t cycle(void) {
  uint64_t t;
  __asm__ volatile ("rdcycle %0" : "=r"(t) :: "memory");
  return t;
}

static float as_float(uint32_t word) {
  union { uint32_t u; float f; } bits = {.u = word};
  return bits.f;
}

static int run(int sample) {
  const uintptr_t row_bytes = WIDTH * sizeof(uint16_t);
  const unsigned bf16 = 10, fp32 = 12;
  EVU_SYNC();
  const uint64_t start = cycle();
  __asm__ volatile ("msetcfg mcfg0,%0\n msetcfg mcfg1,%0\n msetcfg mcfg4,%1\n"
                    "msettilemi 8\n msettileni 128\n msettileki 32\n"
                    "mfence\n msyncregreset sync0\n mzero acc0" :: "r"(bf16), "r"(fp32) : "memory");
  for (unsigned k = 0; k < WIDTH; k += TILE_K)
    __asm__ volatile ("mla tr0,(%0),%2\n mlb tr1,(%1),%2\n mmacc acc0,tr1,tr0"
                      :: "r"(&hidden[0][k]), "r"(&weight[0][k]), "r"(row_bytes) : "memory");
  __asm__ volatile ("msc acc0,(%0),%1\n mrelease sync0\n macquire sync0,%2\n fence rw,rw"
                    :: "r"(dot), "r"((uintptr_t)(COLS*sizeof(float))), "r"(1ul) : "memory");
  const uint64_t ready = cycle();
  for (unsigned r = 0; r < ROWS; ++r) {
    xv_setvli(COLS, 0x10);
    XV_LOAD(1, dot[r], 2);
    XV_CVT_BF16_F32(2, 1);
    xv_setvli(COLS, 8);
    XV_STORE(2, output[r], 1);
  }
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
  const uint64_t end = cycle();
  unsigned errors = 0, differences = 0, top = 0;
  for (unsigned r = 0; r < ROWS; ++r)
    for (unsigned n = 0; n < COLS; ++n) {
      const float value = dot[r][n];
      union {float f; uint32_t u;} raw = {.f = value};
      const unsigned actual = output[r][n], model = target[r][n];
      errors += !(__builtin_fabsf(value - as_float(nearest[r][n])) <= as_float(bound[r][n]));
      errors += actual != ((raw.u + 0x7fff + ((raw.u >> 16) & 1)) >> 16);
      differences += actual != model;
      errors += actual != model && ((actual ^ model) >= 0x8000 || (actual + 1 != model && model + 1 != actual));
      if (r == ROWS-1 && as_float(actual << 16) > as_float((uint32_t)output[r][top] << 16)) top = n;
    }
  errors += top + VOCAB_START != EXPECTED_TOP;
  printf("[CUTE-LM] sample=%d total=%lu matrix=%lu pack=%lu model_diff=%u tile_start=%u top=%u errors=%u\n",
         sample, end-start, ready-start, end-ready, differences, VOCAB_START, VOCAB_START+top, errors);
  return errors != 0;
}

__attribute__((used, noinline)) static int lm_main(void) {
  if (!(XV_CSR_READ(XV_EVCAP) & XV_CAP_CVT_BF16) || xv_setvli(COLS, 0x10) != COLS) return 1;
  int errors = 0;
  for (int sample = -1; sample < 2; ++sample) errors += run(sample);
  printf("[CUTE-LM] %s rows=8 channels=128 k=1024 mmacc_per_run=32\n", errors ? "FAIL" : "PASS");
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\n csrs mstatus,t0\n li t0,9\n csrw 0xbc8,t0\n tail lm_main");
}
