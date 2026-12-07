#include <klib.h>
#include "evu_native_arithmetic.h"

static uint32_t initial[128] __attribute__((aligned(64)));
static uint32_t output[128] __attribute__((aligned(64)));
static volatile unsigned traps __attribute__((used));
static volatile unsigned unexpected __attribute__((used));

__attribute__((naked, used, aligned(4))) static void trap_handler(void) {
  __asm__ volatile (
    "addi sp,sp,-32\nsd t0,0(sp)\nsd t1,8(sp)\nsd t2,16(sp)\n"
    "csrr t0,mepc\nlhu t1,2(t0)\nslli t1,t1,16\nlhu t2,0(t0)\nor t1,t1,t2\n"
    "csrr t2,mtval\nbne t1,t2,1f\ncsrr t2,mcause\nli t1,2\nbeq t1,t2,2f\n"
    "1: la t1,unexpected\nli t2,1\nsw t2,0(t1)\n"
    "2: la t1,traps\nlw t2,0(t1)\naddi t2,t2,1\nsw t2,0(t1)\n"
    "addi t0,t0,4\ncsrw mepc,t0\nld t0,0(sp)\nld t1,8(sp)\nld t2,16(sp)\naddi sp,sp,32\nmret");
}

__attribute__((noinline,used)) static int check_traps(void) {
  const uint64_t cap = XV_CSR_READ(XV_EVCAP);
  const unsigned enabled = !!(cap & XV_CAP_MATRIX_OPERANDS);
  for (unsigned i = 0; i < 128; i++) initial[i] = 0xabcdef00 + i;
  xv_setvli(128, 0x10);
  XV_LOAD(6, initial, 2);
  EVU_SYNC();
  XV_CSR_WRITE(XV_EFFLAGS, 8);
  XV_CSR_WRITE(XV_EVXSAT, 1);
  uintptr_t original;
  __asm__ volatile ("csrrw %0,mtvec,%1" : "=r"(original) : "r"((uintptr_t)trap_handler) : "memory");
  if (!enabled) {
    for (unsigned mode = 16; mode <= 28; mode++) {
      xv_setvli(mode >= 24 && mode <= 26 ? 32 : 1, 0x10);
      XV_NATIVE(6,4,5,XV_NATIVE_MATRIX_OPERAND,mode);
    }
  }
  xv_setvli(1, 0x10);
  /* Retired descriptors must fault even when the requested length was legal. */
  for (unsigned mode = 0; mode < 9; ++mode) {
    XV_NATIVE(6,4,5,2,mode);
    XV_NATIVE(6,4,5,4,mode);
  }
  XV_NATIVE(6,0,5,3,0);
  for (unsigned mode = 0; mode < 3; ++mode) {
    xv_setvli(mode == 0 ? 128 : mode == 1 ? 32 : 16, 0x10);
    XV_NATIVE(6,4,5,0,mode);
    XV_NATIVE(6,4,5,1,mode);
  }
  xv_setvli(32, 0x10);
  XV_NATIVE(6,4,5,5,0);
  XV_NATIVE(6,4,5,6,0);
  xv_setvli(1, 0x10);
  XV_NATIVE(6,4,5,7,15);
  XV_NATIVE(6,4,5,7,29);
  XV_NATIVE(6,4,5,7,272);  /* high reserved descriptor bit */
  XV_NATIVE(6,4,5,7,24);   /* dot requires 32 pairs */
  XV_NATIVE(6,6,5,7,16);
  XV_NATIVE(6,4,6,7,16);
  xv_setvli(0, 0x10);
  XV_NATIVE(6,4,5,4,0);
  XV_NATIVE(6,4,5,7,16);
  xv_setvli(17, 0x10);
  XV_NATIVE(6,4,5,7,28);
  xv_setvli(1, 0x08);
  XV_NATIVE(6,4,5,7,17);
  xv_setvli(1, 0x11);
  XV_NATIVE(6,4,5,7,18);
  /* An empty VL still checks the instruction encoding and fixed block length. */
  xv_setvli(0, 0x10);
  XV_CSR_WRITE(XV_MEVSTATE, 2);
  XV_BINARY(0x30, 6, 4, 5, 3);
  XV_BINARY(0x48, 6, 4, 5, 2);
  XV_BLOCK_AMAX(6, 0, 5);
  unsigned dirty = (XV_CSR_READ(XV_MEVSTATE) & 3) != 2;
  xv_setvli(1, 0x10);
  XV_CSR_WRITE(XV_MEVSTATE, 2);
  XV_BINARY(0x30, 6, 4, 5, 3);
  XV_STORE_E0(6, output);
  EVU_SYNC();
  dirty |= (XV_CSR_READ(XV_MEVSTATE) & 3) != 2 || output[0] != initial[0];
  __asm__ volatile ("csrw mtvec,%0" :: "r"(original) : "memory");
  xv_setvli(128, 0x10);
  XV_STORE(6, output, 2);
  EVU_SYNC();
  unsigned wanted = enabled ? 42 : 55;
  unsigned retired_caps = !!(cap & ((UINT64_C(1) << 35) | (UINT64_C(1) << 38)));
  unsigned errors = dirty || retired_caps || unexpected || traps != wanted || memcmp(initial, output, sizeof(initial)) ||
                    XV_CSR_READ(XV_EFFLAGS) != 8 || XV_CSR_READ(XV_EVXSAT) != 1;
  printf("[OPERAND-TRAP] %s cap36=%u traps=%u expected=%u wrong_cause_or_tval=%u retired_caps=%u\n",
         errors ? "FAIL" : "PASS", enabled, traps, wanted, unexpected, retired_caps);
  return errors;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0,0x2002200\ncsrs mstatus,t0\nli t0,9\ncsrw 0xbc8,t0\ntail check_traps");
}
