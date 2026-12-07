#include <am.h>
#include <klib.h>
#include "evu_csr.h"

void evu_sync_peer(void);

static const uint32_t inputs[4][16] __attribute__((aligned(64))) = {
  { [0] = 1, [15] = 11 }, { [0] = 2, [15] = 22 },
  { [0] = 3, [15] = 33 }, { [0] = 4, [15] = 44 },
};
static volatile uint32_t outputs[4][16] __attribute__((aligned(64)));

/* The synchronization sequence used by GEMM; no matrix computation needed. */
static void gemm_sync0(void) {
  __asm__ volatile (
      ".insn r 0x2b, 4, 0x40, x0, x0, x0\n\t"
      ".insn r 0x2b, 4, 0x48, x0, x0, x0\n\t"
      ".insn r 0x2b, 4, 0x50, x0, %0, x0"
      :: "r"((uint64_t)1) : "memory");
}

int main(void) {
  xv_enable_m(0);
  if (xv_init(512, XV_CAP_RETURNED_VL) || xv_setvli(16, 0x10) != 16) return 1;
  for (unsigned round = 0; round < 4; ++round) {
    if (round == 2) gemm_sync0();  /* sync1 is already 2; sync0 becomes 1. */
    XV_LOAD(1, inputs[round], 2);
    XV_STORE(1, outputs[round], 2);
    if (round == 2) evu_sync_peer();
    else EVU_SYNC();
    /* Read immediately; no extra draining CSR or scalar fence. */
    for (unsigned i = 0; i < 16; ++i)
      if (outputs[round][i] != inputs[round][i]) return 1;
  }
  /* Four EVU releases across the two .c files, without an intervening reset. */
  __asm__ volatile (".insn r 0x2b, 4, 0x50, x0, %0, x1"
                    :: "r"((uint64_t)4) : "memory");
  printf("EVU sync isolation PASS: four sync1 releases across two callers, independent of GEMM sync0\n");
  return 0;
}
