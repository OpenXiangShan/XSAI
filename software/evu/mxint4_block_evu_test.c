#include <klib.h>
#include <stdint.h>
#include "evu_native_arithmetic.h"

typedef union {
  float f[16];
  uint32_t w[16];
  uint8_t b[64];
} __attribute__((aligned(64))) group;
static group input, factor, old, result, payload, metadata;

static void load_sources(void) {
  xv_setvli(16, 0x10);
  XV_LOAD(4, &input, 2);
  XV_LOAD(5, &factor, 2);
  XV_LOAD(6, &old, 2);
}

static void store_result(void) {
  xv_setvli(16, 0x10);
  XV_STORE(6, &result, 2);
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
}

__attribute__((used, noinline)) static int run_block(void) {
  if (xv_init(512, XV_CAP_MATRIX_OPERANDS)) return 1;
  for (unsigned i = 0; i < 64; i++) old.b[i] = 0xab;
  for (unsigned half = 0; half < 2; half++) {
    factor.w[0] = 128;
    for (int i = 0; i < 16; i++) input.f[i] = (i - 8) * 2;
    load_sources();
    xv_setvli(15, 0x10);
    XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,XV_CVT_F32_MXI4);
    store_result();
    if (result.b[7] != 0xa6 || result.b[8] != 0xab) return 2;
    XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,XV_CVT_F32_MXI4);
    store_result();
    for (int i = 0; i < 16; i++) {
      if (((result.b[i / 2] >> (4 * (i & 1))) & 15) != ((i - 8) & 15)) return 3;
    }
    for (int i = 0; i < 8; i++) payload.b[half * 8 + i] = result.b[i];
    input = result;
    load_sources();
    XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,XV_CVT_MXI4_F32);
    store_result();
    for (int i = 0; i < 16; i++) if (result.f[i] != (i - 8) * 2) return 4;
  }
  metadata = old;
  metadata.f[0] = 3.0f;
  metadata.w[1] = 128;
  metadata.w[2] = 126;
  XV_LOAD(4, &payload, 2);
  XV_LOAD(5, &payload, 2);
  XV_LOAD(6, &metadata, 2);
  xv_setvli(32, 0x10);
  XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,XV_DOT_MXI4);
  store_result();
  if (result.f[0] != 691.0f || XV_CSR_READ(XV_EFFLAGS)) return 5;
  for (unsigned i = 1; i < 16; i++) if (result.w[i] != metadata.w[i]) return 6;

  factor.w[0] = 255;
  load_sources();
  xv_setvli(1, 0x10);
  XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,XV_CVT_MXI4_F32);
  store_result();
  if (result.w[0] != 0x7fc00000 || XV_CSR_READ(XV_EFFLAGS) != 16) return 7;
  printf("[MXINT4-BLOCK] PASS lanes=32 dot=691 odd-tail=preserved invalid-scale=NV\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail run_block");
}
