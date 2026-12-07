#include <klib.h>
#include "evu_csr.h"

#define ALIGN __attribute__((aligned(64)))
#include "native_attention_samples.h"

static const uint32_t zero ALIGN;
static uint32_t dot_result ALIGN;
static uint16_t gamma_output[128] ALIGN;

static uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

/* Accumulate in input order with FP32 FMA and keep the running sum in v6. */
static void ordered_dot(const uint16_t *a, const uint16_t *b, unsigned n) {
  xv_setvli(1, 0x10);
  XV_LOAD_E0(6, &zero);
  for (unsigned i = 0; i < n; ++i) {
    xv_setvli(1, 8);
    XV_LOAD(4, a + i, 1);
    XV_LOAD(5, b + i, 1);
    xv_setvli(1, 0x10);
    XV_CVT_F32_BF16(7, 4);
    XV_CVT_F32_BF16(8, 5);
    XV_BINARY(0x33, 6, 8, 7, 2);
  }
  XV_STORE_E0(6, &dot_result);
}

static void vector_dot(const uint16_t *a, const uint16_t *b, unsigned n) {
  xv_setvli(n, 8);
  XV_LOAD(1, a, 1);
  XV_LOAD(2, b, 1);
  xv_setvli(n, 0x10);
  XV_CVT_F32_BF16(3, 1);
  XV_CVT_F32_BF16(4, 2);
  XV_FMUL(5, 3, 4, 2);
  XV_LOAD_E0(7, &zero);
  XV_FREDUCE_SUM(6, 7, 5, 2);
  XV_STORE_E0(6, &dot_result);
}

static unsigned bf16_rne(uint32_t x) {
  return (x + 0x7fff + ((x >> 16) & 1u)) >> 16;
}

static int check_dot(const char *name, const uint16_t *a, const uint16_t *b, unsigned n,
                     unsigned model, uint32_t ordered) {
  int errors = 0;
  for (unsigned round = 0; round < 3; ++round) {
    for (unsigned k = 0; k < 2; ++k) {
      unsigned path = (round + k) % 2;
      drain(); uint64_t t = cycle();
      if (!path) vector_dot(a, b, n);
      else ordered_dot(a, b, n);
      drain(); uint64_t dt = cycle() - t;
      unsigned bad = bf16_rne(dot_result) != model || (path && dot_result != ordered);
      errors += bad;
      if (round || bad) printf("[ATTN-DOT] op=%s path=%u round=%u cycles=%lu fp32=%x ordered=%x model_bf16=%x error=%u\n",
        name, path, round, (unsigned long)dt, dot_result, ordered, model, bad);
    }
  }
  return errors;
}

static int check_gamma(const char *name, const uint16_t *x, const uint16_t *gamma, const uint16_t *expected) {
  int errors = 0;
  for (unsigned round = 0; round < 3; ++round) for (unsigned k = 0; k < 2; ++k) {
    unsigned native = k ^ (round & 1);
    drain(); uint64_t t = cycle();
    xv_setvli(128, 8); XV_LOAD(1, x, 1); XV_LOAD(2, gamma, 1);
    xv_setvli(128, 0x10);
    if (native) XV_BF16_MUL(6, 1, 2);
    else {
      XV_CVT_F32_BF16(3, 1); XV_CVT_F32_BF16(4, 2);
      XV_FMUL(5, 3, 4, 2); XV_CVT_BF16_F32(6, 5);
    }
    xv_setvli(128, 8); XV_STORE(6, gamma_output, 1);
    drain(); uint64_t dt = cycle() - t;
    unsigned mismatches = 0;
    for (unsigned i = 0; i < 128; ++i) mismatches += expected[i] != gamma_output[i];
    errors += mismatches;
    if (round || mismatches) printf("[ATTN-GAMMA] op=%s native=%u round=%u cycles=%lu mismatches=%u\n",
      name, native, round, (unsigned long)dt, mismatches);
  }
  return errors;
}

__attribute__((used, noinline)) static int attention_main(void) {
  const uint64_t required = XV_CAP_BF16_ARITH | XV_CAP_CVT_BF16;
  if ((XV_CSR_READ(XV_EVCAP) & required) != required) return 1;
  int errors = check_dot("qk", qk_a, qk_b, 128, qk_model[0], qk_ordered);
  errors += check_dot("pv", pv_a, pv_b, 32, pv_model[0], pv_ordered);
  errors += check_gamma("q", q_normalized, q_gamma, q_result);
  errors += check_gamma("k", k_normalized, k_gamma, k_result);
  printf("[ATTN] %s gamma_bf16=256 qk_terms=128 pv_terms=32 errors=%d\n", errors ? "FAIL" : "PASS", errors);
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail attention_main");
}
