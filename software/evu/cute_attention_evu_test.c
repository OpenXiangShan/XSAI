#include <klib.h>
#include <stdint.h>
#include "evu_native_arithmetic.h"

#define ALIGN __attribute__((aligned(64)))
#include "cute_attention_samples.h"

enum { ROWS = 8, WIDTH = 128, TILE_K = 32 };
static float scores[ROWS][WIDTH] ALIGN, context[ROWS][WIDTH] ALIGN;
static uint16_t probability[ROWS][WIDTH] ALIGN, output[ROWS][WIDTH] ALIGN;
/* A sliding window contains zero through the query position and the model's
 * finite BF16 additive mask after it. */
static float causal_mask[WIDTH + ROWS] ALIGN;
static const float scale ALIGN = 0.08838834764831845f;
static const float log2e ALIGN = 1.4426950408889634f, zero ALIGN = 0;
static const uint32_t minus_inf ALIGN = 0xff800000;

static inline uint64_t cycle(void) {
  uint64_t now;
  __asm__ volatile ("rdcycle %0" : "=r"(now) :: "memory");
  return now;
}

static void evu_drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static void configure(void) {
  const unsigned bf16 = 10, fp32 = 12;
  __asm__ volatile ("msetcfg mcfg0,%0\n msetcfg mcfg1,%0\n msetcfg mcfg4,%1\n"
                    "msettilemi 8\n msettileni 128\n msettileki 32"
                    :: "r"(bf16), "r"(fp32) : "memory");
}

/* Both inputs arrive token-major. QK uses K[token][dimension] as N-by-K;
 * PV uses mlbt to read V[token][dimension] as K-by-N, directly from memory. */
static inline void matrix(const uint16_t left[][WIDTH], const uint16_t right[][WIDTH],
                          float out[][WIDTH], int transpose_load) {
  const uintptr_t stride = WIDTH * sizeof(uint16_t);
  __asm__ volatile ("mfence\n msyncregreset sync0\n mzero acc0" ::: "memory");
  for (unsigned k = 0; k < WIDTH; k += TILE_K) {
    __asm__ volatile ("mla tr0,(%0),%1" :: "r"(&left[0][k]), "r"(stride) : "memory");
    if (transpose_load)
      __asm__ volatile ("mlbt tr1,(%0),%1" :: "r"(right[k]), "r"(stride) : "memory");
    else
      __asm__ volatile ("mlb tr1,(%0),%1" :: "r"(&right[0][k]), "r"(stride) : "memory");
    __asm__ volatile ("mmacc acc0,tr1,tr0" ::: "memory");
  }
  __asm__ volatile ("msc acc0,(%0),%1\n mrelease sync0\n macquire sync0,%2\n fence rw,rw"
                    :: "r"(out), "r"((uintptr_t)(WIDTH * sizeof(float))), "r"(1ul) : "memory");
}

static void softmax(void) {
  xv_setvli(WIDTH, 0x10);
  XV_LOAD_E0(20, &scale);
  XV_LOAD_E0(21, &minus_inf);
  XV_LOAD_E0(22, &zero);
  XV_LOAD_E0(23, &log2e);
  for (unsigned r = 0; r < ROWS; ++r) {
    xv_setvli(WIDTH, 0x10);
    XV_LOAD(1, scores[r], 2);
    XV_CVT_BF16_F32(2, 1);
    XV_CVT_F32_BF16(3, 2);
    XV_FMUL_SCALAR(4, 20, 3);
    XV_CVT_BF16_F32(5, 4);
    XV_CVT_F32_BF16(6, 5);
    XV_LOAD(7, causal_mask + ROWS - 1 - r, 2);
    XV_FADD(8, 6, 7, 2);
    XV_FREDUCE_MAX(9, 21, 8, 2);
    XV_FSUB_SCALAR(10, 9, 8);
    XV_FMUL_SCALAR(11, 23, 10);
    XV_EXP2(12, 11, 2);
    XV_FREDUCE_SUM(13, 22, 12, 2);
    XV_BROADCAST(14, 13, 2);
    XV_FDIV(15, 14, 12, 2);
    XV_CVT_BF16_F32(16, 15);
    xv_setvli(WIDTH, 8);
    XV_STORE(16, probability[r], 1);
  }
  evu_drain();
}

static void pack_output(void) {
  for (unsigned r = 0; r < ROWS; ++r) {
    xv_setvli(WIDTH, 0x10);
    XV_LOAD(1, context[r], 2);
    XV_CVT_BF16_F32(2, 1);
    xv_setvli(WIDTH, 8);
    XV_STORE(2, output[r], 1);
  }
  evu_drain();
}

static unsigned bf16(float value) {
  union { float f; uint32_t u; } bits = {.f = value};
  return (bits.u + 0x7fff + ((bits.u >> 16) & 1)) >> 16;
}

static float from_bits(uint32_t word) {
  union { uint32_t u; float f; } bits = {.u = word};
  return bits.f;
}

static int run(int sample) {
  evu_drain();
  const uint64_t start = cycle();
  configure();
  matrix(query, key, scores, 0);
  const uint64_t qk_done = cycle();
  softmax();
  const uint64_t p_done = cycle();
  matrix(probability, value, context, 1);
  const uint64_t pv_done = cycle();
  pack_output();
  const uint64_t end = cycle();
  unsigned q_err = 0, p_err = 0, model_diff = 0, v_err = 0, mask_err = 0;
  for (unsigned r = 0; r < ROWS; ++r)
    for (unsigned j = 0; j < WIDTH; ++j) {
      q_err += bf16(scores[r][j]) != qk_ref[r][j];
      p_err += probability[r][j] != prob_ref[r][j];
      unsigned actual = output[r][j], model = output_ref[r][j];
      model_diff += actual != model;
      unsigned adjacent = (actual ^ model) < 0x8000 &&
                          (actual + 1 == model || model + 1 == actual);
      v_err += actual != bf16(context[r][j]) || (actual != model && !adjacent);
      v_err += !(__builtin_fabsf(context[r][j] - from_bits(pv_nearest[r][j])) <= from_bits(pv_bound[r][j]));
      if (sample < 0 && actual != model) {
        union { float f; uint32_t u; } raw = {.f = context[r][j]};
        printf("[CUTE-PV] query=%u dim=%u model=%x output=%x raw=%x nearest=%x bound=%x\n",
               WIDTH - ROWS + r, j, model, actual, raw.u, pv_nearest[r][j], pv_bound[r][j]);
      }
      if (j > WIDTH - ROWS + r) mask_err += probability[r][j] != 0;
    }
  printf("[CUTE-ATTN] sample=%d total=%lu qk=%lu softmax=%lu pv=%lu pack=%lu "
         "qk_diff=%u prob_diff=%u out_diff=%u pv_err=%u mask_err=%u\n",
         sample, end - start, qk_done - start, p_done - qk_done, pv_done - p_done,
         end - pv_done, q_err, p_err, model_diff, v_err, mask_err);
  return q_err || p_err || v_err || mask_err;
}

__attribute__((used, noinline)) static int attention_main(void) {
  const uint64_t required = XV_CAP_GATHER_IMM | XV_CAP_CVT_BF16;
  if ((XV_CSR_READ(XV_EVCAP) & required) != required || xv_setvli(WIDTH, 0x10) != WIDTH)
    return 1;
  for (unsigned i = WIDTH; i < WIDTH + ROWS; ++i) causal_mask[i] = -0x1.fep127f;
  int errors = 0;
  for (int sample = -1; sample < 2; ++sample) errors += run(sample);
  printf("[CUTE-ATTN] %s rows=8 keys=128 head_dim=128 mmacc_per_run=8\n", errors ? "FAIL" : "PASS");
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\n csrs mstatus,t0\n li t0,9\n csrw 0xbc8,t0\n tail attention_main");
}
