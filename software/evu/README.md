# External Vector Unit (EVU)

EVU executes XSAI's `custom0` vector instructions with its own register file. A guest uses the scalar core to configure the EVU and issue commands. `XV_LOAD` and `XV_STORE` transfer data between the register file and shared memory. CUTE uses its own register file for matrix operations.

## Hardware and reference profiles

XSAI enables the EVU explicitly. All three profiles below provide 32 vector registers of 512 bytes each, a 512-bit datapath, compact low-precision conversion, block quantization, and packed BF16 add/multiply. Build the NEMU reference with `CONFIG_CUSTOM_EVU=y` and match its optional features to the selected RTL.

| XSAI `CONFIG` | Additional EVCAP bits | Additional NEMU options |
| --- | --- | --- |
| `DefaultExternalVectorMatrixConfig` | — | Base EVU reference defconfig |
| `MatrixOperandExternalVectorMatrixConfig` | 36 (13 matrix operand conversion/dot modes) | `CUSTOM_EVU_MATRIX_OPERANDS` |
| `PackedE4M3ExternalVectorMatrixConfig` | 36 and 37 (packed E4M3FN product to FP32) | `CUSTOM_EVU_MATRIX_OPERANDS` and `CUSTOM_EVU_PACKED_E4M3_PRODUCT` |

## Programming interface

The public instruction macros live in [evu_intrinsics.h](include/evu_intrinsics.h), CSR and context helpers in [evu_csr.h](include/evu_csr.h), and matrix operand descriptors in [evu_native_arithmetic.h](include/evu_native_arithmetic.h).

On an EVU-equipped platform, M-mode software calls `xv_enable_m(0)` before accessing EVU CSRs. `xv_init(512, required_caps)` checks the interface revision, register size and all requested capability bits. Vector register numbers in the macros are compile-time constants. For example, a guest can add two FP32 arrays as follows.

```c
#include <stddef.h>
#include "evu_csr.h"

int add_f32(const float *a, const float *b, float *out, size_t n) {
  xv_enable_m(0);
  if (xv_init(512, XV_CAP_RETURNED_VL)) return -1;
  while (n) {
    size_t vl = xv_setvli(n, 0x10);       /* e32/m1, up to 128 elements */
    XV_LOAD(1, a, 2);
    XV_LOAD(2, b, 2);
    XV_FADD(3, 1, 2, 2);
    XV_STORE(3, out, 2);
    a += vl;
    b += vl;
    out += vl;
    n -= vl;
  }
  EVU_SYNC();
  __asm__ volatile ("fence rw,rw" ::: "memory");
  return 0;
}
```

Link [evu_sync.c](evu_sync.c) once per program. Its `EVU_SYNC()` runtime owns **sync1** and uses `mrelease`/`macquire` to drain older EVU commands, including final STORE acknowledgements. The matrix helpers use **sync0**. When passing a tensor, synchronize the producer before the consumer loads it. Give concurrent writers separate 64-byte lines because a partial-line store can perform a read-modify-write.

## Build and run a guest

From the XSAI root, initialize dependencies with `make init`. Set `AM_HOME` to nexus-am, `LLVM_HOME` to the XSAI RISC-V LLVM installation, and `NEMU_HOME` to the matching NEMU checkout. Matrix guests need LLVM with the `zames` and `zmasync` extensions. The base profile can be built and checked with these commands.

```sh
export NOOP_HOME="$PWD"
export PATH="$LLVM_HOME/bin:$PATH"
make -C "$NEMU_HOME" riscv64-xs-evu-ref_defconfig
make -C "$NEMU_HOME" -j8
make emu CONFIG=DefaultExternalVectorMatrixConfig MMA_BACKEND=cpu -j8
make -C software/evu ARCH=riscv64-xs TOOLCHAIN=LLVM NAME=vector_add_evu_test
./build/emu --diff "$NEMU_HOME/build/riscv64-nemu-interpreter-so" \
  -i software/evu/build/vector_add_evu_test-riscv64-xs.bin -C 100000000
```

For an optional profile, enable its NEMU options using `make -C "$NEMU_HOME" menuconfig` after selecting the base defconfig and before building the shared library. Generate the simulator for the same profile in a clean build directory. A completed run reports the guest's success message and `HIT GOOD TRAP`. The EVU difftest summary gives checked stores, checked completions and pending work. The vector-add guest exercises both stores and completions and finishes with `pending=0`.

| Guest (`NAME`) | What it checks |
| --- | --- |
| `vector_add_evu_test`, `rvv_math_evu_test` | Integer SEW, arithmetic, returned VL, groups, tails, guard bytes and flags |
| `csr_context_evu_test`, `virtual_memory_evu_test` | Independent EVU context, Sv39 translation, permissions and precise memory faults |
| `low_precision_evu_test`, `bf16_arithmetic_evu_test` | Packed conversions, BF16 arithmetic, sticky flags and untouched bytes |
| `matrix_operand_evu_test`, `matrix_operand_trap_evu_test`, `packed_e4m3_evu_test` | Optional instructions, descriptor legality and capability gating |
| `sync_isolation_evu_test`, `matrix_evu_sync_test`, `fp8_matrix_tiles_evu_test` | Shared sync1 across translation units, CUTE/EVU ownership, checked multi-tile output |
| `rmsnorm_nvfp4_tile128x64_evu_test` | End-to-end RMSNorm and quantized output with a guest reference |

For matrix operand configurations, `bash software/evu/scripts/check_native_arithmetic_emu.sh EMU NEMU_SO OUTPUT_DIR` builds five self-checking guests and checks their RTL/REF completion records. Run focused RTL suites with `mill -i xiangshan.test.testOnly evu.EvuCompletionSelectorSpec xiangshan.evucheck.EvuAmuCompletionSpec`.

## FP8 kernels and fixtures

[evu_fp8_matrix_tiles.h](include/evu_fp8_matrix_tiles.h) provides the overlapping CUTE projection and EVU epilogue for full 8×128 output tiles. The [FP8 dispatch API](include/r4_close_dispatch.h) also supports expanded and packed EVU execution. Select `XV_FP8_ALLOW_MATRIX` when the caller owns the matrix context. Use `XV_FP8_MATCHED_PROFILE` only for the [published timing profile](include/r4_close_routes.h). Unmatched configurations use the expanded EVU path.

To exercise dispatch using exact synthetic tensors and the packed profile, generate the fixture and build from the XSAI root.

```sh
fixture="$PWD/software/evu/build/dispatch-fixture"
python3 software/evu/scripts/generate_fp8_dispatch_smoke.py "$fixture"
make -C software/evu ARCH=riscv64-xs TOOLCHAIN=LLVM NAME=fp8_dispatch_evu_test CUTE_FIXTURE_DIR="$fixture"
```

`scripts/prepare_bf16_weight_tile.py` prepares one CUTE BF16 weight tile from packed MXINT4, MXE2M3, MXE3M2, MXFP4 or NVFP4 groups. Callers apply the original scales to each FP32 partial. Model-specific guests accept caller-provided tensor headers through the fixture directory variables in the [Makefile](Makefile).

EVU difftest supports in-process squash replay with the matching NEMU reference. File-based emulator snapshots omit the EVU reference state and are disabled in EVU difftest builds. The guest context-save helpers operate on architectural state after draining the engine.
