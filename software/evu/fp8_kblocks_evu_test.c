#include <klib.h>
#include <stdint.h>
#include "evu_qwen_fp8.h"

#define ALIGN __attribute__((aligned(64)))
#include "fp8_kblocks_samples.h"

enum { G = 8, P = 3, N = XV_QWEN_G128 };
enum path { REPEAT, SHARED, PACKED, SHARED_CODES };
static uint32_t raw[G][P] ALIGN, scaled[G][P] ALIGN, prefix[G][P] ALIGN;
static xv_qwen_fp8_block encoded[G] ALIGN;
static uint32_t final[P] ALIGN, checked_final[P];
static const uint32_t zero ALIGN = 0;

static inline void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static inline uint64_t read_cycles(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static float as_float(uint32_t bits) {
  union { float f; uint32_t u; } x = {.u = bits};
  return x.f;
}

static uint32_t as_bits(float f) {
  union { float f; uint32_t u; } x = {.f = f};
  return x.u;
}

/* Caller keeps one seed per projection in v24..v26. The live activation
 * in v8/v5 is shared. v18 can keep the expanded A across all three consumers.
 * Preencoded and on-the-fly shared paths use exactly the same consumer. */
static inline void load_packed(unsigned g) {
  xv_setvli(N, 0);
  XV_LOAD(8, &act_codes[g * N], 0);
  xv_setvli(N, 0x10);
  XV_LOAD_E0(5, &act_scales[g]);
}

static inline void consume(unsigned g, unsigned p, int audit) {
  const unsigned block = g * P + p;
  xv_setvli(N, 0);
  XV_LOAD(16, &weight_codes[block * N], 0);
  xv_setvli(N, 0x10);
  XV_LOAD_E0(17, &weight_scales[block]);
  XV_CVT_F32_E4M3(19, 16);
  XV_FMUL(20, 18, 19, 2);
  XV_FREDUCE_SUM(21, 30, 20, 2);
  XV_FMUL_E0(22, 5, 21);
  XV_FMUL_E0(23, 17, 22);
  if (audit) {
    XV_STORE_E0(21, &raw[g][p]);
    XV_STORE_E0(23, &scaled[g][p]);
  }
#define ACCUMULATE(REG) do { \
    XV_FADD_E0(REG, 23, REG); \
    if (audit) XV_STORE_E0(REG, &prefix[g][p]); \
  } while (0)
  switch (p) {
    case 0: ACCUMULATE(24); break;
    case 1: ACCUMULATE(25); break;
    default: ACCUMULATE(26); break;
  }
#undef ACCUMULATE
}

static uint64_t compute(enum path mode, int audit) {
  drain();
  uint64_t start = read_cycles();
  xv_setvli(N, 0x10);
  XV_LOAD_E0(24, &zero); XV_LOAD_E0(25, &zero); XV_LOAD_E0(26, &zero);
  XV_LOAD_E0(30, &zero);
  for (unsigned g = 0; g < G; ++g) {
    for (unsigned p = 0; p < P; ++p) {
      if (p == 0 || mode == REPEAT) {
        if (mode == PACKED) load_packed(g);
        else xv_qwen_fp8_quantize_g128(&input_bf16[g * N]);
      }
      if (p == 0 || mode == REPEAT || mode == SHARED_CODES) XV_CVT_F32_E4M3(18, 8);
      consume(g, p, audit);
    }
    if (audit) xv_qwen_fp8_enqueue_store_g128(&encoded[g]);
  }
  xv_setvli(N, 0x10);
  XV_STORE_E0(24, &final[0]); XV_STORE_E0(25, &final[1]); XV_STORE_E0(26, &final[2]);
  drain();
  return read_cycles() - start;
}

static int audit_blocks(void) {
  int errors = 0, raw_diffs = 0, prefix_diffs = 0;
  float seed[P] = {0};
  compute(SHARED, 1);
  for (unsigned g = 0; g < G; ++g) {
    errors += as_bits(encoded[g].scale) != act_scales[g];
    for (unsigned k = 0; k < N; ++k) errors += encoded[g].codes[k] != act_codes[g * N + k];
    for (unsigned p = 0; p < P; ++p) {
      unsigned i = g * P + p;
      float delta = as_float(raw[g][p]) - as_float(exact_dots[i]);
      float bound = as_float(dot_bounds[i]);
      errors += !(delta >= -bound && delta <= bound);
      raw_diffs += raw[g][p] != exact_dots[i];
      float with_a = as_float(raw[g][p]) * as_float(act_scales[g]);
      float with_both = with_a * as_float(weight_scales[i]);
      errors += as_bits(with_both) != scaled[g][p];
      seed[p] = seed[p] + with_both;
      errors += as_bits(seed[p]) != prefix[g][p];
      prefix_diffs += prefix[g][p] != exact_prefixes[i];
      printf("[KTRACE] g=%u p=%u raw=%08x scaled=%08x prefix=%08x\n",
        g, p, raw[g][p], scaled[g][p], prefix[g][p]);
    }
  }
  for (unsigned p = 0; p < P; ++p) {
    checked_final[p] = as_bits(seed[p]);
    errors += final[p] != checked_final[p];
  }
  printf("[KAUDIT] codes=1024 scales=8 dots=24 prefixes=24 raw_diffs=%d prefix_diffs=%d errors=%d\n",
    raw_diffs, prefix_diffs, errors);
  return errors;
}

static int timed(enum path mode, int sample) {
  const uint64_t clocks = compute(mode, 0);
  unsigned errors = 0;
  for (unsigned p = 0; p < P; ++p) errors += final[p] != checked_final[p];
  printf("[KROI] sample=%d mode=%d cycles=%lu q=%08x k=%08x v=%08x errors=%u\n",
    sample, mode, (unsigned long)clocks, final[0], final[1], final[2], errors);
  return errors;
}

static int kblocks_main(void) __attribute__((used, noinline));
static int kblocks_main(void) {
  if (!xv_qwen_fp8_supported()) return 1;
  int errors = audit_blocks();
  const enum path order[4][4] = {
    {REPEAT, SHARED, SHARED_CODES, PACKED}, {SHARED, PACKED, REPEAT, SHARED_CODES},
    {PACKED, SHARED_CODES, SHARED, REPEAT}, {SHARED_CODES, REPEAT, PACKED, SHARED}
  };
  for (unsigned p = 0; p < 4; ++p) errors += timed(order[0][p], -1);
  for (unsigned sample = 0; sample < 4; ++sample)
    for (unsigned p = 0; p < 4; ++p)
      errors += timed(order[sample][p], sample);
  if (errors) return 1;
  printf("[KBLOCKS] PASS\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2200\ncsrs mstatus, t0\nli t0, 9\ncsrw 0xbc8, t0\ntail kblocks_main\n");
}
