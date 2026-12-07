#include <klib.h>
#include <stdint.h>
#include "evu_csr.h"

/* MRELEASE and EVU commands share the scalar writeback lane. Reset and wait
 * on the same architectural index so misrouting the token cannot pass. */
#define CHECK_SYNC(n) do { \
    uintptr_t one = 1; \
    __asm__ volatile ("msyncregreset sync" #n "\n mrelease sync" #n \
                      "\n macquire sync" #n ", %0" :: "r"(one) : "memory"); \
  } while (0)

__attribute__((used, noinline)) static int sync_main(void) {
  // With the EVU context off, matrix release still has normal permission.
  CHECK_SYNC(0);
  xv_enable_m(0);
  xv_setvli(17, 0x10);
  EVU_SYNC(); /* sync1 belongs to the EVU producer. */
  xv_setvli(33, 0x08);
  CHECK_SYNC(2);
  xv_setvli(9, 0);
  CHECK_SYNC(3);
  EVU_SYNC();
  printf("[MATRIX-SYNC] PASS matrix-registers=3 evu-registers=1\n");
  return 0;
}

__attribute__((naked)) int main(void) {
  __asm__ volatile ("li t0, 0x2002200\n csrs mstatus, t0\n csrw 0xbc8, zero\n tail sync_main");
}
