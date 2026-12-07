#include <klib.h>
#include <stdint.h>
#include "evu_csr.h"

#define ALIGN __attribute__((aligned(64)))
#include "bf16_qwen_samples.h"

enum { BYTES = 512, WORDS = BYTES / 2 };
static uint16_t a[WORDS] ALIGN, b[WORDS] ALIGN, initial[WORDS] ALIGN, out[WORDS] ALIGN;
static const struct { uint16_t a, b, add, mul; uint8_t fa, fm; } pairs[] = {
  {0x3f80, 0x3f80, 0x4000, 0x3f80,  0,  0},
  {0x3f80, 0x3b80, 0x3f80, 0x3b80,  1,  0},
  {0x7f7f, 0x4000, 0x7f7f, 0x7f80,  1,  5},
  {0x0080, 0x3f7f, 0x3f7f, 0x0080,  1,  3},
  {0x0092, 0x3f60, 0x3f60, 0x0080,  1,  1},
  {0x0001, 0x3f00, 0x3f00, 0x0000,  1,  3},
  {0x7f81, 0x3f80, 0x7fc0, 0x7fc0, 16, 16},
  {0xff80, 0x7f80, 0x7fc0, 0xff80, 16,  0},
  {0x0000, 0x7f80, 0x7f80, 0x7fc0,  0, 16},
  {0x8000, 0x8000, 0x8000, 0x0000,  0,  0}
};
static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw, rw" ::: "memory");
}

static int tiny_products(void) {
  // Isolate each result so UF from a different lane cannot mask a bad flag.
  const uint16_t lhs[] = {0x0080, 0x0092}, rhs[] = {0x3f7f, 0x3f60};
  const unsigned expected_flags[] = {3, 1};
  for (unsigned i = 0; i < 2; i++) {
    a[0] = lhs[i];
    b[0] = rhs[i];
    __asm__ volatile ("fence rw, rw" ::: "memory");
    xv_setvl(1, 0x10);
    XV_LOAD(4, a, 1);
    XV_LOAD(5, b, 1);
    XV_CSR_WRITE(XV_EFFLAGS, 0);
    XV_BF16_MUL(8, 5, 4);
    drain();
    unsigned flags = XV_CSR_READ(XV_EFFLAGS);
    XV_STORE(8, out, 1);
    drain();
    if (out[0] != 0x0080 || flags != expected_flags[i]) {
      printf("[BF16] tiny a=%x b=%x got=%x flags=%x want_flags=%x\n",
             (unsigned)lhs[i], (unsigned)rhs[i], (unsigned)out[0], flags, expected_flags[i]);
      return 1;
    }
  }
  return 0;
}

static int edges(void) {
  const unsigned lengths[] = {0, 1, 31, 32, 33, 65, 128};
  const unsigned count = sizeof(pairs) / sizeof(pairs[0]);
  for (unsigned i = 0; i < WORDS; i++) {
    a[i] = pairs[i % count].a; b[i] = pairs[i % count].b;
    initial[i] = 0x5a00 ^ i;
  }
  __asm__ volatile ("fence rw, rw" ::: "memory");
  xv_setvli(BYTES, 0);
  XV_LOAD(4, a, 0);
  XV_LOAD(5, b, 0);
  for (unsigned mode = 0; mode < 2; mode++)
    for (unsigned op = 0; op < 2; op++)
      for (unsigned n = 0; n < sizeof(lengths)/sizeof(lengths[0]); n++) {
        unsigned vl = lengths[n];
        xv_setvli(BYTES, 0);
        XV_LOAD(8, initial, 0);
        XV_CSR_WRITE(XV_EFFLAGS, 8); // Pre-existing DZ must survive.
        XV_CSR_WRITE(XV_EVXSAT, 1);
        if (xv_setvl(vl, mode ? 0x50 : 0x10) != vl) return 1;
        if (op) { XV_BF16_MUL(8, 5, 4); }
        else { XV_BF16_ADD(8, 5, 4); }
        drain();
        unsigned flags = XV_CSR_READ(XV_EFFLAGS), want = 8;
        xv_setvli(BYTES, 0);
        XV_STORE(8, out, 0);
        drain();
        for (unsigned i = 0; i < WORDS; i++) {
          unsigned j = i % count, expected = initial[i];
          if (i < vl) {
            expected = op ? pairs[j].mul : pairs[j].add;
            want |= op ? pairs[j].fm : pairs[j].fa;
          }
          if (out[i] != expected) {
            printf("[BF16] mismatch vta=%u mul=%u vl=%u lane=%u got=%x want=%x\n",
                   mode, op, vl, i, (unsigned)out[i], expected);
            return 1;
          }
        }
        if (flags != want || XV_CSR_READ(XV_EVXSAT) != 1 || (XV_CSR_READ(XV_EVSTATUS) & 2)) {
          printf("[BF16] status mul=%u vl=%u flags=%x want=%x\n", op, vl, flags, want);
          return 1;
        }
      }
  return tiny_products();
}

// Inputs include the rotated query and the two frequency tables. Each product
// remains in the EVU VRF until the dependent add reads it.
static inline uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static int qwen_samples(unsigned native, uint64_t *elapsed) {
  XV_CSR_WRITE(XV_EFFLAGS, 0);
  drain();
  uint64_t start = cycle();
  xv_setvli(32, 0x08);
  XV_LOAD(2, rope_q_left_a, 1);
  XV_LOAD(3, rope_q_left_b, 1);
  XV_LOAD(4, rope_q_right_a, 1);
  XV_LOAD(5, rope_q_right_b, 1);
  XV_LOAD(6, gate_a, 1);
  XV_LOAD(7, gate_b, 1);
  XV_LOAD(8, residual_attn_a, 1);
  XV_LOAD(9, residual_attn_b, 1);
  xv_setvli(32, 0x10);
  if (native) {
    XV_BF16_MUL(10, 3, 2);
    XV_BF16_MUL(11, 5, 4);
    XV_BF16_ADD(12, 11, 10);
    XV_BF16_MUL(13, 7, 6);
    XV_BF16_ADD(14, 9, 8);
  } else {
    // Each operation has its own BF16 result boundary, including both RoPE products.
#define VIA_FP32(op, vd, vs1, vs2) do { \
    XV_CVT_F32_BF16(16, vs1); XV_CVT_F32_BF16(17, vs2); \
    op(18, 16, 17, 2); XV_CVT_BF16_F32(vd, 18); \
  } while (0)
    VIA_FP32(XV_FMUL, 10, 3, 2);
    VIA_FP32(XV_FMUL, 11, 5, 4);
    VIA_FP32(XV_FADD, 12, 11, 10);
    VIA_FP32(XV_FMUL, 13, 7, 6);
    VIA_FP32(XV_FADD, 14, 9, 8);
#undef VIA_FP32
  }
  xv_setvli(32, 0x08);
  XV_STORE(12, out, 1);
  XV_STORE(13, out + 32, 1);
  XV_STORE(14, out + 64, 1);
  drain();
  *elapsed = cycle() - start;
  return memcmp(out, rope_q_add_out, 64) || memcmp(out + 32, gate_out, 64) ||
         memcmp(out + 64, residual_attn_out, 64) || XV_CSR_READ(XV_EFFLAGS) != 1 ||
         (XV_CSR_READ(XV_EVSTATUS) & 2);
}

__attribute__((used, noinline)) static int bf16_main(void) {
  uint64_t caps = XV_CAP_BF16_ARITH | XV_CAP_CVT_BF16;
  if ((XV_CSR_READ(XV_EVCAP) & caps) != caps || XV_CSR_READ(XV_EVLENB) != BYTES) {
    printf("[BF16] capability or VLEN mismatch\n");
    return 1;
  }
  if (edges()) return 1;
  uint64_t elapsed[2];
  // Warm both paths, then alternate the execution order in two measured pairs.
  for (unsigned round = 0; round < 3; round++) {
    for (unsigned j = 0; j < 2; j++) {
      unsigned native = j ^ (round & 1);
      if (qwen_samples(native, &elapsed[native])) {
        printf("[BF16] Qwen mismatch native=%u round=%u\n", native, round);
        return 1;
      }
    }
    if (round) printf("[BF16-ROI] pair=%u via_fp32=%lu native=%lu\n", round,
                      (unsigned long)elapsed[0], (unsigned long)elapsed[1]);
  }
  printf("[BF16] PASS edge_cases=30 register_bytes=512 qwen_outputs=96\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2200\ncsrs mstatus, t0\nli t0, 9\ncsrw 0xbc8, t0\ntail bf16_main\n");
}
