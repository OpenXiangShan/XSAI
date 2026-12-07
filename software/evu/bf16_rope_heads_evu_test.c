#include <klib.h>
#include <stdint.h>
#include "evu_qwen_rope.h"

#define ALIGN __attribute__((aligned(64)))
#include "bf16_rope_heads.h"

/* Put guards on both sides of each head store. */
static struct {
  uint16_t before[32], data[128], after[32];
} output[2] ALIGN;

static uint64_t cycle(void) {
  uint64_t value;
  __asm__ volatile ("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}

static void drain(void) {
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

static int measure(unsigned shared, uint64_t *elapsed) {
  memset(output, 0xa5, sizeof(output));
  XV_CSR_WRITE(XV_EFFLAGS, 0);
  drain();
  uint64_t start = cycle();
  xv_qwen_rope128_prepare(cos64, sin64);
  xv_qwen_rope128_head(query, output[0].data);
  if (!shared) xv_qwen_rope128_prepare(cos64, sin64);
  xv_qwen_rope128_head(key, output[1].data);
  drain();
  *elapsed = cycle() - start;
  if (memcmp(output[0].data, query_rotated, sizeof(query_rotated)) ||
      memcmp(output[1].data, key_rotated, sizeof(key_rotated))) return 1;
  for (unsigned h = 0; h < 2; ++h)
    for (unsigned i = 0; i < 32; ++i)
      if (output[h].before[i] != 0xa5a5 || output[h].after[i] != 0xa5a5) return 1;
  return XV_CSR_READ(XV_EFFLAGS) != 1 || (XV_CSR_READ(XV_EVSTATUS) & 2);
}

__attribute__((used, noinline)) static int rope_main(void) {
  if (!xv_qwen_rope128_supported()) return 1;
  for (unsigned round = 0; round < 3; ++round) {
    uint64_t elapsed[2];
    for (unsigned i = 0; i < 2; ++i) {
      unsigned shared = i ^ (round & 1);
      if (measure(shared, &elapsed[shared])) {
        printf("[ROPE] mismatch round=%u shared=%u\n", round, shared);
        return 1;
      }
    }
    if (round) printf("[ROPE] pair=%u reload=%lu shared=%lu\n",
                      round, (unsigned long)elapsed[0], (unsigned long)elapsed[1]);
  }
  printf("[ROPE] PASS heads=2 channels=128 bf16_outputs=256 guard_bytes=256\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2200\ncsrs mstatus, t0\nli t0, 9\ncsrw 0xbc8, t0\ntail rope_main\n");
}
