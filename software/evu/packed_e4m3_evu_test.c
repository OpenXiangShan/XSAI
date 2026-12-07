#include <klib.h>
#include "evu_csr.h"

enum { WORDS = 128 };
#define ALIGN __attribute__((aligned(64)))
static uint8_t a[WORDS] ALIGN, b[WORDS] ALIGN;
static uint32_t initial[WORDS] ALIGN, baseline[WORDS] ALIGN, actual[WORDS] ALIGN;
static volatile unsigned traps __attribute__((used)), bad __attribute__((used));

__attribute__((naked,used,aligned(4))) static void trap(void) {
  __asm__ volatile (
    "addi sp,sp,-32\n sd t0,0(sp)\n sd t1,8(sp)\n sd t2,16(sp)\n"
    "csrr t0,mcause\n li t1,2\n beq t0,t1,1f\n la t0,bad\n li t1,1\n sw t1,0(t0)\n"
    "1: csrr t0,mepc\n lhu t1,2(t0)\n slli t1,t1,16\n lhu t2,0(t0)\n or t1,t1,t2\n"
    "csrr t2,mtval\n beq t1,t2,2f\n la t1,bad\n li t2,1\n sw t2,0(t1)\n"
    "2: addi t0,t0,4\n csrw mepc,t0\n la t0,traps\n lw t1,0(t0)\n addi t1,t1,1\n sw t1,0(t0)\n"
    "ld t0,0(sp)\n ld t1,8(sp)\n ld t2,16(sp)\n addi sp,sp,32\n mret");
}

static unsigned check(unsigned vl, unsigned tail_agnostic, unsigned same_source) {
  xv_setvli(WORDS,0);
  XV_LOAD(4,a,0); XV_LOAD(5,b,0);
  xv_setvli(WORDS,0x10);
  XV_LOAD(6,initial,2); XV_LOAD(7,initial,2);
  xv_setvl(vl,0x10 | (tail_agnostic << 6));
  XV_CVT_F32_E4M3(8,4);
  if (same_source) { XV_FMUL(6,8,8,2); }
  else { XV_CVT_F32_E4M3(9,5); XV_FMUL(6,8,9,2); }
  XV_CSR_WRITE(XV_EFFLAGS,8);
  if (same_source) { XV_MUL_F32_E4M3(7,4,4); }
  else { XV_MUL_F32_E4M3(7,4,5); }
  unsigned flags = XV_CSR_READ(XV_EFFLAGS);
  xv_setvli(WORDS,0x10);
  XV_STORE(6,baseline,2); XV_STORE(7,actual,2); EVU_SYNC();
  unsigned errors = flags != 8;
  for (unsigned i=0; i<WORDS; ++i) {
    uint32_t expected = i < vl ? baseline[i] : initial[i];
    if (actual[i] != expected) {
      if (!errors) printf("[P16] mismatch vl=%u i=%u expected=%x got=%x\n",vl,i,expected,actual[i]);
      errors++;
    }
  }
  return errors;
}

__attribute__((used,noinline)) static int run(void) {
  static const unsigned lengths[] = {0,1,15,16,17,63,64,65,127,128};
  unsigned enabled = !!(XV_CSR_READ(XV_EVCAP) & XV_CAP_PACKED_E4M3_MUL);
  for (unsigned i=0; i<WORDS; ++i) {
    a[i] = (17*i+3)&255; b[i] = (23*i+1)&255; initial[i] = 0xd15ea500u+i;
  }
  a[0] = 0x80; b[0] = 0x38;
  a[1] = 0x01; b[1] = 0x81;
  a[2] = 0x7f; b[2] = 0xff;
  a[3] = 0xfe; b[3] = 0x7e;
  unsigned errors = 0;
  if (enabled)
    for (unsigned i=0; i<sizeof(lengths)/sizeof(lengths[0]); ++i)
      for (unsigned vta=0; vta<2; ++vta) errors += check(lengths[i],vta,i&1);
  uintptr_t old, handler=(uintptr_t)trap;
  xv_setvli(0,0x10);
  __asm__ volatile ("csrrw %0,mtvec,%1" : "=r"(old) : "r"(handler) : "memory");
  if (enabled) {
    XV_MUL_F32_E4M3(4,4,5); XV_MUL_F32_E4M3(5,4,5);
    XV_BINARY(0x2f,6,4,5,1);
    xv_setvli(1,0x11); XV_MUL_F32_E4M3(6,4,5);
  } else { XV_MUL_F32_E4M3(6,4,5); }
  __asm__ volatile ("csrw mtvec,%0" :: "r"(old) : "memory");
  errors += traps != (enabled ? 4 : 1) || bad;
  printf("[P16] enabled=%u cases=%u traps=%u bad=%u errors=%u %s\n",enabled,enabled?20:0,
         traps,bad,errors,errors?"FAIL":"PASS");
  return errors != 0;
}
__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\n csrs mstatus,t0\n li t0,9\n csrw 0xbc8,t0\n tail run");
}
