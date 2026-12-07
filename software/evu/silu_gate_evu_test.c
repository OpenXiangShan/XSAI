#include <klib.h>
#include <stdint.h>
#include "evu_csr.h"
#include "silu_gate_samples.h"

enum { LANES = 128, METHODS = 3 };
_Static_assert(SILU_WIDTH % LANES == 0, "fixture must contain complete FP32 vectors");
static uint16_t middle[SILU_WIDTH] __attribute__((aligned(64)));
static uint16_t out[SILU_WIDTH] __attribute__((aligned(64)));
static uint16_t checked[METHODS][SILU_WIDTH] __attribute__((aligned(64)));

static inline uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw, rw" ::: "memory");
}

/* v10 holds d = 1 + exp(-abs(x)), v12 the reciprocal estimate and v3 the
 * FP32 constant 2. Each of the three instructions rounds to FP32. */
static inline void refine(void) {
  XV_FMUL(13, 12, 10, 2);
  XV_FSUB(13, 13, 3, 2);
  XV_FMUL(12, 13, 12, 2);
}

static uint64_t run(unsigned steps, int save_middle) {
  static const float constants[] = {-1.4426950408889634f, 1.0f, 2.0f};
  drain();
  uint64_t start = cycle();
  xv_setvli(LANES, 0x10);
  XV_LOAD_E0(1, constants);
  XV_LOAD_E0(2, constants + 1);
  XV_LOAD_E0(3, constants + 2);
  XV_BROADCAST(3, 3, 2);
  for (unsigned i = 0; i < SILU_WIDTH; i += LANES) {
    xv_setvli(LANES, 0x08);
    XV_LOAD(4, gate + i, 1);
    XV_LOAD(5, up + i, 1);
    xv_setvli(LANES, 0x10);
    XV_CVT_F32_BF16(6, 4);
    XV_FABS(7, 6, 2);
    XV_FMUL_SCALAR(7, 1, 7);
    XV_EXP2(8, 7, 2);
    XV_FADD_SCALAR(10, 2, 8);
    // 0 < exp(-abs(x)) <= 1, so max(x, x*e) selects x*e for negative x.
    XV_FMUL(9, 6, 8, 2);
    XV_FMAX(11, 6, 9, 2);
    if (steps == 0) {
      XV_FDIV(14, 10, 11, 2);
    } else {
      XV_FREC7(12, 10, 2);
      refine();
      if (steps == 2) refine();
      XV_FMUL(14, 12, 11, 2);
    }
    XV_CVT_BF16_F32(15, 14);
    XV_BF16_MUL(16, 5, 15);
    xv_setvli(LANES, 0x08);
    if (save_middle) XV_STORE(15, middle + i, 1);
    XV_STORE(16, out + i, 1);
  }
  drain();
  return cycle() - start;
}

static float widen(uint16_t bf) {
  union { uint32_t u; float f; } value = {.u = (uint32_t)bf << 16};
  return value.f;
}

// Finite BF16 inputs from the capture. The exact product fits in FP32.
static uint16_t bf_product(uint16_t a, uint16_t b) {
  union { float f; uint32_t u; } product = {.f = widen(a) * widen(b)};
  return (product.u + 0x7fff + ((product.u >> 16) & 1)) >> 16;
}

static int check(unsigned steps) {
  unsigned mid_diff = 0, final_diff = 0, outside = 0, mul_errors = 0;
  for (unsigned i = 0; i < SILU_WIDTH; i++) {
    if (middle[i] != ideal_mid[i]) {
      mid_diff++;
      double ideal = widen(ideal_mid[i]);
      double error = __builtin_fabs(widen(middle[i]) - ideal);
      if (!(error <= 1e-15 + 0.008 * __builtin_fabs(ideal))) outside++;
    }
    final_diff += out[i] != captured_out[i];
    uint16_t expected = middle[i] == ideal_mid[i] ? captured_out[i] : bf_product(middle[i], up[i]);
    mul_errors += out[i] != expected;
  }
  printf("[SILU-CHECK] steps=%u elements=%u mid_diff=%u final_diff=%u outside_r1=%u mul_errors=%u\n",
         steps, SILU_WIDTH, mid_diff, final_diff, outside, mul_errors);
  memcpy(checked[steps], out, sizeof(out));
  return outside || mul_errors || (steps != 1 && (mid_diff || final_diff));
}

__attribute__((used, noinline)) static int silu_main(void) {
  const uint64_t caps = XV_CAP_BF16_ARITH | XV_CAP_CVT_BF16 | XV_CAP_RVV_MATH;
  if ((XV_CSR_READ(XV_EVCAP) & caps) != caps || xv_setvli(LANES, 0x10) != LANES) return 1;
  for (unsigned steps = 0; steps < METHODS; steps++) {
    run(steps, 1);
    if (check(steps)) return 1;
  }
  for (unsigned round = 0; round < 2; round++) {
    for (unsigned index = 0; index < METHODS; index++) {
      unsigned steps = round ? METHODS - 1 - index : index;
      uint64_t elapsed = run(steps, 0);
      if (memcmp(checked[steps], out, sizeof(out)) || (XV_CSR_READ(XV_EVSTATUS) & 2)) return 1;
      printf("[SILU-ROI] round=%u steps=%u elements=%u cycles=%lu\n",
             round, steps, SILU_WIDTH, (unsigned long)elapsed);
    }
  }
  printf("[SILU] PASS\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2200\ncsrs mstatus, t0\nli t0, 9\ncsrw 0xbc8, t0\ntail silu_main\n");
}
