#ifndef XSAI_EVU_NATIVE_ARITHMETIC_H
#define XSAI_EVU_NATIVE_ARITHMETIC_H

#include "evu_csr.h"

#define XV_CAP_MATRIX_OPERANDS (UINT64_C(1) << 36)
enum { XV_NATIVE_MATRIX_OPERAND = 7 };
enum xv_matrix_operand_operation {
  XV_CVT_F32_I4 = 16, XV_CVT_F32_U4, XV_CVT_I4_F32, XV_CVT_U4_F32,
  XV_CVT_F32_MXE2M3, XV_CVT_F32_MXE3M2, XV_CVT_MXE2M3_F32, XV_CVT_MXE3M2_F32,
  XV_DOT_MXI4, XV_DOT_MXE2M3, XV_DOT_MXE3M2, XV_CVT_F32_MXI4, XV_CVT_MXI4_F32
};

/* The integer register carries the mode and the second vector source index.
 * The first vector source and destination are encoded in the instruction. */
#define XV_NATIVE(vd, vs2, vs1, family, mode) do { \
  const uint64_t evu_descriptor_ = (uint64_t)(vs1) | ((uint64_t)(family) << 5) | \
                                   ((uint64_t)(mode) << 8); \
  __asm__ volatile (".insn r 0x0b, 2, 0x7e, " XV_XREG(vd) ", %0, " XV_XREG(vs2) \
                    :: "r"(evu_descriptor_) : "memory"); \
} while (0)

#endif
