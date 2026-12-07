#ifndef XSAI_EVU_CSR_H
#define XSAI_EVU_CSR_H

#include "evu_intrinsics.h"

/* Independent EVU CSRs, RV64. Core fcsr/vcsr/vstart are unrelated. */
#define XV_EVCFG 0x8c0
#define XV_EFFLAGS 0x8c1
#define XV_EVXSAT 0x8c2
#define XV_MEVSTATE 0xbc8
#define XV_EVLENB 0xcd0
#define XV_EVCAP 0xcd1
/* EVCAP bit 25 is reserved and reads zero: no direct matrix coupling. */
#define XV_CAP_GATHER_IMM (UINT64_C(1) << 26)
#define XV_CAP_RETURNED_VL (UINT64_C(1) << 27)
#define XV_CAP_RVV_MATH (UINT64_C(1) << 28)
#define XV_CAP_LOW_PRECISION (UINT64_C(1) << 29)
#define XV_CAP_BLOCK_QUANT (UINT64_C(1) << 30)
/* Packed CVT groups: each bit promises the complete group. */
#define XV_CAP_CVT_RAW_EXTENSION (UINT64_C(1) << 31)
#define XV_CAP_CVT_MX_EXTENSION (UINT64_C(1) << 32)
#define XV_CAP_CVT_BF16 (UINT64_C(1) << 33)
#define XV_CAP_BF16_ARITH (UINT64_C(1) << 34)
#define XV_CAP_PACKED_E4M3_MUL (UINT64_C(1) << 37)
#define XV_CONTEXT_MAGIC UINT64_C(0x4556554354580002)
#define XV_EVSTATUS 0xcd2
#define XV_EVCAUSE 0xcd3
#define XV_EVEPC 0xcd4
#define XV_EVTVAL 0xcd5
#define XV_ALLOW_U 4
#define XV_ALLOW_S 8
#define XV_ERROR_ACK 256
#define XV_CONFIGURED (UINT64_C(1) << 40)
#define XV_CSR_READ(addr) ({ uint64_t xv_csr_value_; \
  __asm__ volatile ("csrr %0, " XV_STR(addr) : "=r"(xv_csr_value_) :: "memory"); xv_csr_value_; })
#define XV_CSR_WRITE(addr, value) do { uint64_t xv_csr_value_ = (uint64_t)(value); \
  __asm__ volatile ("csrw " XV_STR(addr) ", %0" :: "r"(xv_csr_value_) : "memory"); } while (0)

/* Call after EVU CSR access is enabled. Check the interface revision, exact
 * register size in bytes and all requested features without changing EVU state. */
static inline int xv_init(uint64_t required_vlenb, uint64_t required_caps) {
  const uint64_t caps = XV_CSR_READ(XV_EVCAP);
  if ((caps & UINT64_C(0xff)) != 2 || (caps & required_caps) != required_caps) return -1;
  return XV_CSR_READ(XV_EVLENB) == required_vlenb ? 0 : -1;
}

/* M-mode only. U/S also require mstateen0.C, and U additionally sstateen0.C.
 * Set Initial only if Off; never relabel an existing Dirty context as clean. */
static inline void xv_enable_m(unsigned access) {
  uint64_t value = XV_CSR_READ(XV_MEVSTATE);
  XV_CSR_WRITE(XV_MEVSTATE, (value & 3 ? value : value | 1) | (access & 12));
}

/* M-mode restoration only, including Configured=0 and VILL. Normal code uses
 * xv_setvli/xv_setvl, which return VL without an extra draining CSR read. */
static inline void xv_restore_config(uint64_t cfg) {
  XV_CSR_WRITE(XV_EVCFG, cfg);
}

/* Diagnostic error registers describe the first error since ACK. ACK clears
 * only the record; a failed operation can have partial writes and must not be retried blindly. */
typedef struct {
  uint64_t vr[32][64] __attribute__((aligned(64)));
  uint64_t abi, cfg, fflags, vxsat, state;
  uint64_t status, cause, pc, tval;
} xv_context;

/* Context helpers require VLEN=4096 and M-mode. Return -1 for an
 * unsupported/disabled context, -2 for an error requiring software handling.
 * CSR reads drain all old work before changing the temporary save configuration.
 * Read-only error records are copied for diagnosis, not restored into hardware. */
static inline int xv_context_save(xv_context *ctx) {
  if (xv_init(sizeof(ctx->vr[0]), XV_CAP_RETURNED_VL)) return -1;
  ctx->abi = XV_CONTEXT_MAGIC;
  ctx->state = XV_CSR_READ(XV_MEVSTATE);
  if (!(ctx->state & 3)) return -1;
  ctx->status = XV_CSR_READ(XV_EVSTATUS);
  ctx->cause = XV_CSR_READ(XV_EVCAUSE);
  ctx->pc = XV_CSR_READ(XV_EVEPC);
  ctx->tval = XV_CSR_READ(XV_EVTVAL);
  if (ctx->status & 2) return -2;
  ctx->cfg = XV_CSR_READ(XV_EVCFG);
  ctx->fflags = XV_CSR_READ(XV_EFFLAGS);
  ctx->vxsat = XV_CSR_READ(XV_EVXSAT);
  xv_setvli(512, 0);
  XV_STORE(0, ctx->vr[0], 0);
  XV_STORE(1, ctx->vr[1], 0);
  XV_STORE(2, ctx->vr[2], 0);
  XV_STORE(3, ctx->vr[3], 0);
  XV_STORE(4, ctx->vr[4], 0);
  XV_STORE(5, ctx->vr[5], 0);
  XV_STORE(6, ctx->vr[6], 0);
  XV_STORE(7, ctx->vr[7], 0);
  XV_STORE(8, ctx->vr[8], 0);
  XV_STORE(9, ctx->vr[9], 0);
  XV_STORE(10, ctx->vr[10], 0);
  XV_STORE(11, ctx->vr[11], 0);
  XV_STORE(12, ctx->vr[12], 0);
  XV_STORE(13, ctx->vr[13], 0);
  XV_STORE(14, ctx->vr[14], 0);
  XV_STORE(15, ctx->vr[15], 0);
  XV_STORE(16, ctx->vr[16], 0);
  XV_STORE(17, ctx->vr[17], 0);
  XV_STORE(18, ctx->vr[18], 0);
  XV_STORE(19, ctx->vr[19], 0);
  XV_STORE(20, ctx->vr[20], 0);
  XV_STORE(21, ctx->vr[21], 0);
  XV_STORE(22, ctx->vr[22], 0);
  XV_STORE(23, ctx->vr[23], 0);
  XV_STORE(24, ctx->vr[24], 0);
  XV_STORE(25, ctx->vr[25], 0);
  XV_STORE(26, ctx->vr[26], 0);
  XV_STORE(27, ctx->vr[27], 0);
  XV_STORE(28, ctx->vr[28], 0);
  XV_STORE(29, ctx->vr[29], 0);
  XV_STORE(30, ctx->vr[30], 0);
  XV_STORE(31, ctx->vr[31], 0);
  EVU_SYNC();
  ctx->status = XV_CSR_READ(XV_EVSTATUS);
  if (ctx->status & 2) {
    ctx->cause = XV_CSR_READ(XV_EVCAUSE);
    ctx->pc = XV_CSR_READ(XV_EVEPC);
    ctx->tval = XV_CSR_READ(XV_EVTVAL);
    xv_restore_config(ctx->cfg);
    return -2;
  }
  xv_restore_config(ctx->cfg);
  XV_CSR_WRITE(XV_EFFLAGS, ctx->fflags);
  XV_CSR_WRITE(XV_EVXSAT, ctx->vxsat);
  XV_CSR_WRITE(XV_MEVSTATE, ctx->state);
  return 0;
}

static inline int xv_context_restore(const xv_context *ctx) {
  if (ctx->abi != XV_CONTEXT_MAGIC || !(ctx->state & 3)) return -1;
  if (xv_init(sizeof(ctx->vr[0]), XV_CAP_RETURNED_VL)) return -1;
  if (ctx->status & 2) return -2;
  xv_enable_m(0);
  if (XV_CSR_READ(XV_EVSTATUS) & 2) return -2;
  xv_setvli(512, 0);
  XV_LOAD(0, ctx->vr[0], 0);
  XV_LOAD(1, ctx->vr[1], 0);
  XV_LOAD(2, ctx->vr[2], 0);
  XV_LOAD(3, ctx->vr[3], 0);
  XV_LOAD(4, ctx->vr[4], 0);
  XV_LOAD(5, ctx->vr[5], 0);
  XV_LOAD(6, ctx->vr[6], 0);
  XV_LOAD(7, ctx->vr[7], 0);
  XV_LOAD(8, ctx->vr[8], 0);
  XV_LOAD(9, ctx->vr[9], 0);
  XV_LOAD(10, ctx->vr[10], 0);
  XV_LOAD(11, ctx->vr[11], 0);
  XV_LOAD(12, ctx->vr[12], 0);
  XV_LOAD(13, ctx->vr[13], 0);
  XV_LOAD(14, ctx->vr[14], 0);
  XV_LOAD(15, ctx->vr[15], 0);
  XV_LOAD(16, ctx->vr[16], 0);
  XV_LOAD(17, ctx->vr[17], 0);
  XV_LOAD(18, ctx->vr[18], 0);
  XV_LOAD(19, ctx->vr[19], 0);
  XV_LOAD(20, ctx->vr[20], 0);
  XV_LOAD(21, ctx->vr[21], 0);
  XV_LOAD(22, ctx->vr[22], 0);
  XV_LOAD(23, ctx->vr[23], 0);
  XV_LOAD(24, ctx->vr[24], 0);
  XV_LOAD(25, ctx->vr[25], 0);
  XV_LOAD(26, ctx->vr[26], 0);
  XV_LOAD(27, ctx->vr[27], 0);
  XV_LOAD(28, ctx->vr[28], 0);
  XV_LOAD(29, ctx->vr[29], 0);
  XV_LOAD(30, ctx->vr[30], 0);
  XV_LOAD(31, ctx->vr[31], 0);
  EVU_SYNC();
  if (XV_CSR_READ(XV_EVSTATUS) & 2) return -2;
  xv_restore_config(ctx->cfg);
  XV_CSR_WRITE(XV_EFFLAGS, ctx->fflags);
  XV_CSR_WRITE(XV_EVXSAT, ctx->vxsat);
  XV_CSR_WRITE(XV_MEVSTATE, ctx->state);
  return 0;
}

#endif
