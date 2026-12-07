#include <klib.h>
#include <stdint.h>
#include "evu_qwen_fp8.h"
#include "fp8_qkv_group_samples.h"

/* Qwen layer 0, token 0, k=0..127 and output channel 0 of Q/K/V. */
enum { N = XV_QWEN_G128 };
static float answer[3][16] __attribute__((aligned(64)));
static xv_qwen_fp8_block saved __attribute__((aligned(64)));
static uint16_t edge_input[N] __attribute__((aligned(64)));

static inline uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static inline void drain(void) { EVU_SYNC(); __asm__ volatile ("fence rw,rw" ::: "memory"); }

/* Read v8/v5 and the v30 +0 seed, preserving all three. v16..v23 are
 * private to this consumer. Each projection loads its own codes and scale. */
static inline void consume(int n, const uint8_t *weight, const uint32_t *scale) {
  xv_setvli(N, 0); XV_LOAD(16, weight, 0);
  xv_setvli(N, 0x10);
  XV_LOAD_E0(17, scale);
  XV_CVT_F32_E4M3(18, 8); XV_CVT_F32_E4M3(19, 16);
  XV_FMUL(20, 18, 19, 2); XV_FREDUCE_SUM(21, 30, 20, 2);
  XV_FMUL_E0(22, 5, 21); XV_FMUL_E0(23, 17, 22);
  XV_STORE_E0(23, answer[n]);
}

static uint32_t bits(float f) { union { float f; uint32_t u; } x = { .f = f }; return x.u; }

static int run(int shared, int sample, int zero_block) {
  const uint16_t *input = zero_block ? edge_input : x_bf16;
  drain();
  const uint64_t begin = cycle();
  xv_qwen_fp8_quantize_g128(input);
  consume(0, q_codes, q_scale);
  if (!shared) xv_qwen_fp8_quantize_g128(input);
  consume(1, k_codes, k_scale);
  if (!shared) xv_qwen_fp8_quantize_g128(input);
  consume(2, v_codes, v_scale);
  drain();
  const uint64_t elapsed = cycle() - begin;
  /* Register-pair readback verifies the encode outside the timed QKV path. */
  xv_qwen_fp8_store_g128(&saved);
  int errors = bits(saved.scale) != (zero_block ? 0x3f800000 : expected_scale[0]);
  for (int i = 0; i < N; ++i)
    errors += saved.codes[i] != (zero_block ? 0 : expected_payload[i]);
  const uint32_t expected[3] = { q_answer[0], k_answer[0], v_answer[0] };
  for (int i = 0; i < 3; ++i)
    if (bits(answer[i][0]) != (zero_block ? 0 : expected[i])) {
      printf("[QKV] output=%d actual=%x expected=%x\n", i, bits(answer[i][0]), zero_block ? 0 : expected[i]);
      ++errors;
    }
  printf(zero_block ? "[QKV-ZERO] sample=%d shared=%d encodes=%d outputs=3 cycles=%lu errors=%d\n" :
                      "[QKV] sample=%d shared=%d encodes=%d outputs=3 cycles=%lu errors=%d\n",
         sample, shared, shared ? 1 : 3, (unsigned long)elapsed, errors);
  return errors;
}

static int check_min_bf16(void) {
  /* Now a nonzero block: lane zero has the smallest negative subnormal,
   * odd lanes have negative zero. 2^-133 / 448 rounds to 0x00000092. */
  edge_input[0] = 0x8001;
  xv_qwen_fp8_quantize_g128(edge_input);
  xv_qwen_fp8_store_g128(&saved);
  int errors = bits(saved.scale) != 146;
  for (int i = 0; i < N; ++i)
    errors += saved.codes[i] != (i == 0 ? 0xfe : (i & 1) ? 0x80 : 0);
  printf("[QKV-EDGE] min_bf16 scale=%x errors=%d\n", bits(saved.scale), errors);
  return errors;
}

static int qkv_main(void) __attribute__((used, noinline));
static int qkv_main(void) {
  if (!xv_qwen_fp8_supported()) return 1;
  int failures = run(0, -1, 0);
  failures += run(1, -1, 0);
  failures += run(0, 0, 0);
  failures += run(1, 0, 0);
  failures += run(1, 1, 0);
  failures += run(0, 1, 0);
  for (int i = 1; i < N; i += 2) edge_input[i] = 0x8000;
  failures += run(0, 0, 1);
  failures += run(1, 0, 1);
  failures += check_min_bf16();
  if (failures) return 1;
  printf("[QKV] PASS\n");
  return 0;
}
__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2200\ncsrs mstatus, t0\nli t0, 9\ncsrw 0xbc8, t0\ntail qkv_main\n");
}
