#include <klib.h>
#include <stdint.h>
#include "evu_csr.h"
#include "embodied_vision_samples.h"

enum { PIXELS = sizeof(vision_pixels), LANES = 128, GUARD = 16 };
enum { DIVIDE, RECIPROCAL, SCALAR_TABLE, MODES };
static uint32_t result[GUARD + PIXELS + GUARD] __attribute__((aligned(64)));
static uint32_t divisors[LANES] __attribute__((aligned(64)));
static const float one = 1.0f, two = 2.0f, two_over_255 = 2.0f / 255.0f;

static uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static int measure(unsigned round, unsigned mode) {
  uint32_t *out = result + GUARD;
  memset(result, 0xa5, sizeof(result));
  drain();
  XV_CSR_WRITE(XV_EFFLAGS, 0);
  uint64_t start = cycle();
  if (mode == SCALAR_TABLE) {
    // All 256 uint8 input codes fit into a 1 KiB table of FP32 results.
    // The CPU executes this alternative and writes the same FP32 layout.
    for (unsigned i = 0; i < PIXELS; ++i) out[i] = vision_reference[vision_pixels[i]];
  } else {
    xv_setvli(LANES, 0x10);
    XV_LOAD_E0(3, &one);
    if (mode == DIVIDE) {
      XV_LOAD(4, divisors, 2);
      XV_LOAD_E0(5, &two);
    } else {
      XV_LOAD_E0(5, &two_over_255);
    }
    for (unsigned i = 0; i < PIXELS; i += LANES) {
      unsigned count = PIXELS - i < LANES ? PIXELS - i : LANES;
      xv_setvli(count, 0);
      XV_LOAD(6, vision_pixels + i, 0);
      xv_setvli(count, 0x10);
      XV_CVT_F32_U8(7, 6);
      if (mode == DIVIDE) {
        XV_FDIV(8, 4, 7, 2);
        XV_FMUL_SCALAR(9, 5, 8);
      } else {
        XV_FMUL_SCALAR(9, 5, 7);
      }
      XV_FSUB_SCALAR(10, 3, 9);
      XV_STORE(10, out + i, 2);
    }
  }
  drain();
  uint64_t ticks = cycle() - start;
  unsigned flags = XV_CSR_READ(XV_EFFLAGS), mismatches = 0, changed = 0, guards = 0;
  const uint32_t *expected = mode == RECIPROCAL ? vision_reciprocal : vision_reference;
  for (unsigned i = 0; i < PIXELS; ++i) {
    unsigned code = vision_pixels[i];
    mismatches += out[i] != expected[code];
    changed += out[i] != vision_reference[code];
  }
  for (unsigned i = 0; i < GUARD; ++i) {
    guards += result[i] != 0xa5a5a5a5u;
    guards += out[PIXELS+i] != 0xa5a5a5a5u;
  }
  printf("[VISION] round=%u mode=%u words=%u mismatch=%u changed=%u guards=%u flags=%u cycles=%lu\n",
         round, mode, PIXELS, mismatches, changed, guards, flags, (unsigned long)ticks);
  return mismatches || guards || flags != (mode != SCALAR_TABLE);
}

__attribute__((used, noinline)) static int vision_main(void) {
  if (xv_init(512, XV_CAP_CVT_RAW_EXTENSION) || xv_setvli(LANES, 0x10) != LANES) return 1;
  for (unsigned i = 0; i < LANES; ++i) divisors[i] = 0x437f0000u; // 255.0f
  for (unsigned round = 0; round < 3; ++round) {
    for (unsigned pos = 0; pos < MODES; ++pos) {
      if (measure(round, (round + pos) % MODES)) return 1;
    }
  }
  printf("[VISION] PASS\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2002200\ncsrs mstatus, t0\nli t0, 9\ncsrw 0xbc8, t0\ntail vision_main");
}
