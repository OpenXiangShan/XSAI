#include <klib.h>
#include "evu_csr.h"

#define ALIGN __attribute__((aligned(64)))
#include "native_lm_head_sample.h"

static const uint32_t zero ALIGN;
static uint32_t fp32_bits ALIGN;
static uint16_t bf16_bits ALIGN;

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static uint64_t cycles(void) {
  uint64_t now;
  __asm__ volatile ("rdcycle %0" : "=r"(now) :: "memory");
  return now;
}

static uint64_t logit(int ordered) {
  drain();
  uint64_t begin = cycles();
  xv_setvli(1, 0x10); XV_LOAD_E0(6, &zero);
  if (ordered) {
    for (unsigned i = 0; i < 1024; ++i) {
      xv_setvli(1, 8);
      XV_LOAD(1, lm_hidden + i, 1); XV_LOAD(2, lm_weight + i, 1);
      xv_setvli(1, 0x10);
      XV_CVT_F32_BF16(3, 1); XV_CVT_F32_BF16(4, 2);
      XV_BINARY(0x33, 6, 4, 3, 2);
    }
  } else {
    for (unsigned start = 0; start < 1024; start += 128) {
      xv_setvli(128, 8);
      XV_LOAD(1, lm_hidden + start, 1); XV_LOAD(2, lm_weight + start, 1);
      xv_setvli(128, 0x10);
      XV_CVT_F32_BF16(3, 1); XV_CVT_F32_BF16(4, 2);
      XV_FMUL(5, 3, 4, 2);
      XV_FREDUCE_SUM(6, 6, 5, 2);  /* Eight 128-term reductions retain their seed in the VRF. */
    }
  }
  xv_setvli(1, 0x10); XV_CVT_BF16_F32(7, 6);
  xv_setvli(1, 8); XV_STORE(7, &bf16_bits, 1);
  drain();
  uint64_t elapsed = cycles() - begin;
  xv_setvli(1, 0x10); XV_STORE_E0(6, &fp32_bits); drain();
  return elapsed;
}

__attribute__((used, noinline)) static int lm_main(void) {
  uint64_t caps = XV_CAP_CVT_BF16;
  if ((XV_CSR_READ(XV_EVCAP) & caps) != caps) return 1;
  unsigned errors = 0;
  for (unsigned round = 0; round < 3; ++round) {
    for (unsigned k = 0; k < 2; ++k) {
      unsigned ordered = k ^ (round & 1);
      uint64_t elapsed = logit(ordered);
      unsigned bad = bf16_bits != lm_model || (ordered && fp32_bits != lm_ordered);
      errors += bad;
      if (round || bad)
        printf("[LM-HEAD] path=%u round=%u cycles=%lu fp32=%08x bf16=%04x model=%04x error=%u\n",
          ordered, round, (unsigned long)elapsed, fp32_bits, bf16_bits, lm_model, bad);
    }
  }
  printf("[LM-HEAD] %s vocab=%u token=%u terms=1024 errors=%u\n",
    errors ? "FAIL" : "PASS", lm_vocab, lm_token, errors);
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail lm_main");
}
