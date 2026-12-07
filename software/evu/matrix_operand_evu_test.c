#include <klib.h>
#include "evu_native_arithmetic.h"

typedef union { uint8_t b[512]; uint32_t w[128]; } __attribute__((aligned(64))) image;
static image a, b, initial, expected, output;
static int check(unsigned mode, unsigned vl, unsigned flags) {
  xv_setvli(128, 0x10);
  XV_LOAD(4, &a, 2); XV_LOAD(5, &b, 2); XV_LOAD(6, &initial, 2);
  XV_CSR_WRITE(XV_EFFLAGS, 0);
  xv_setvli(vl, 0x10);
  XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,mode);
  xv_setvli(128, 0x10);
  XV_STORE(6, &output, 2); EVU_SYNC();
  for (unsigned i = 0; i < sizeof(output); ++i)
    if (expected.b[i] != output.b[i]) {
      printf("[OPERAND] mode=%u byte=%u actual=%x expected=%x\n",mode,i,output.b[i],expected.b[i]);
      return 1;
    }
  return XV_CSR_READ(XV_EFFLAGS) != flags;
}

static void prepare(void) {
  for (unsigned i = 0; i < sizeof(initial); i++) {
    a.b[i] = b.b[i] = 0; initial.b[i] = (uint8_t)(0xad + i);
  }
  expected = initial;
}

__attribute__((used,noinline)) static int run_modes(void) {
  if (xv_init(512, XV_CAP_MATRIX_OPERANDS)) return 1;
  unsigned errors = 0;
  for (unsigned mode = 16; mode <= 28; mode++) {
    prepare();
    b.b[0] = 128;
    if (mode >= 24 && mode <= 26) {
      unsigned code = mode == 24 ? 0x11 : mode == 25 ? 8 : 12;
      for (unsigned i = 0; i < (mode == 24 ? 16u : 32u); i++) a.b[i] = b.b[i] = code;
      initial.w[0] = 0x3f800000; initial.w[1] = 126; initial.w[2] = 129;
      expected = initial; expected.w[0] = 0x42820000; /* 1+32*0.5*4 = 65 */
      errors += check(mode, 32, 0);
    } else if (mode == 16 || mode == 17 || mode == 27) {
      for (unsigned i = 0; i < 15; i++) a.w[i] = mode == 27 ? 0x40a00000 : 0x40200000;
      for (unsigned i = 0; i < 7; i++) expected.b[i] = 0x22;
      expected.b[7] = (initial.b[7] & 0xf0) | 2;
      errors += check(mode, 15, 1);
    } else if (mode == 20 || mode == 21) {
      for (unsigned i = 0; i < 15; i++) { a.w[i] = 0xc0000000; expected.b[i] = mode == 20 ? 40 : 44; }
      errors += check(mode, 15, 0);
      b.b[0] = 255; expected = initial; expected.b[0] = 31;
      errors += check(mode, 1, 16);
    } else {
      for (unsigned i = 0; i < 15; i++) {
        if (mode == 22 || mode == 23) a.b[i] = mode == 22 ? 0xe8 : 0xec;
        else a.b[i / 2] = 0xff;
        expected.w[i] = mode == 19 ? 0x41700000 : mode == 18 ? 0xbf800000 : 0xc0000000;
      }
      errors += check(mode, 15, 0);
    }
  }
  printf("[OPERAND] %s modes=13 register-bytes=512 errors=%u\n",errors ? "FAIL":"PASS",errors);
  return errors != 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail run_modes");
}
