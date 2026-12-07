#include "evu_intrinsics.h"

/* The single-hart AM startup does not set tp. The dual-hart startup sets
 * tp to _stack_top on hart 0 and a distinct base on hart 1. Both are usable
 * in S mode; keeping the counters in .bss does not require AM TLS setup. */
static uint64_t *hart_next_target(void) {
#ifdef DUAL_CORE
  extern char _stack_top[];
  uintptr_t tp;
  __asm__("mv %0, tp" : "=r"(tp));
  static uint64_t next[2];
  return &next[tp != (uintptr_t)_stack_top];
#else
  static uint64_t next;
  return &next;
#endif
}

void evu_sync(void) {
  uint64_t *next = hart_next_target();
  uint64_t target = *next;
  /* Also restart after UINT64_MAX, once the previous acquire has returned. */
  if (target == 0) {
    __asm__ volatile (".insn r 0x2b, 4, 0x40, x0, x0, " XV_XREG(EVU_SYNC_TOKEN) ::: "memory");
    target = 1;
  }
  /* rs2 encodes the sync index, not a GPR operand. rs1 supplies the target. */
  __asm__ volatile (
      ".insn r 0x2b, 4, 0x48, x0, x0, " XV_XREG(EVU_SYNC_TOKEN) "\n\t"
      ".insn r 0x2b, 4, 0x50, x0, %0, " XV_XREG(EVU_SYNC_TOKEN)
      :: "r"(target) : "memory");
  *next = target + 1;
}
