# Build one bare-metal test using the server's Abstract Machine toolchain.
# Example: make -C software/evu ARCH=riscv64-xs TOOLCHAIN=LLVM NAME=online_softmax_evu_test

NAME ?= vector_add_evu_test
# Keep SRCS as a makefile variable rather than a command-line variable.  A
# command-line SRCS is inherited by the recursive AM_HOME build and would make
# the AM support library try to compile this application source as its own.
SRCS := $(NAME).c evu_sync.c
ifeq ($(NAME),sync_isolation_evu_test)
SRCS += tests/evu_sync_peer.c
endif
INC_DIR += $(CURDIR)/include
# Separate each application's objects from older shared build/am-build files.
DST_DIR := $(CURDIR)/build/obj/$(NAME)

CUTE_FIXTURE_TESTS := cute_attention_evu_test cute_linear_evu_test cute_lm_head_evu_test \
  fp8_dispatch_evu_test
ifneq ($(filter $(NAME),fp8_matrix_evu_test fp8_matrix_tiles_evu_test matrix_evu_sync_test $(CUTE_FIXTURE_TESTS)),)
MARCH = rv64gc_zba_zbb_zbc_zbs_zbkb_zbkc_zbkx_zknd_zkne_zknh_zkr_zksed_zksh_zkt_zames_zmasync
OBJDUMP_FLAGS ?= --mattr=+zames,+zmasync
endif

ifneq ($(filter $(NAME),$(CUTE_FIXTURE_TESTS)),)
CUTE_FIXTURE_DIR ?= $(CURDIR)/build
INC_DIR += $(CUTE_FIXTURE_DIR)
CFLAGS += -ffp-contract=off -fno-tree-vectorize -fno-tree-slp-vectorize
endif

ifeq ($(NAME),mxint4_projection_evu_test)
MXINT4_FIXTURE_DIR ?= $(CURDIR)/build
INC_DIR += $(MXINT4_FIXTURE_DIR)
CFLAGS += -ffp-contract=off -fno-tree-vectorize -fno-tree-slp-vectorize
endif

ifeq ($(NAME),fp8_matrix_evu_test)
FP8_MATRIX_FIXTURE_DIR ?= $(CURDIR)/build
INC_DIR += $(FP8_MATRIX_FIXTURE_DIR)
CFLAGS += -ffp-contract=off -fno-tree-vectorize -fno-tree-slp-vectorize
endif

ifneq ($(filter $(NAME),silu_gate_evu_test native_hidden_norm_evu_test fp8_kblocks_evu_test),)
QWEN_FIXTURE_DIR ?= $(CURDIR)/build
INC_DIR += $(QWEN_FIXTURE_DIR)
endif

ifeq ($(NAME),vector_memory_path_evu_test)
MEM_PATH_CASE ?= 0
MEM_PATH_CACHE ?= -1
MEM_PATH_EVICT_KIB ?= 256
MEM_PATH_EVICT_PASSES ?= 2
MEM_PATH_ITERS ?= 8
MEM_PATH_WARMUP ?= 1
MEM_PATH_RESIDENT_VL ?= 128
MEM_PATH_GROUP ?= 0
MEM_PATH_TRANSPORT_CHECK ?= 0
CFLAGS += -DMEM_PATH_CASE=$(MEM_PATH_CASE) -DMEM_PATH_CACHE=$(MEM_PATH_CACHE)
CFLAGS += -DMEM_PATH_EVICT_KIB=$(MEM_PATH_EVICT_KIB) -DMEM_PATH_EVICT_PASSES=$(MEM_PATH_EVICT_PASSES)
CFLAGS += -DMEM_PATH_ITERS=$(MEM_PATH_ITERS) -DMEM_PATH_WARMUP=$(MEM_PATH_WARMUP) -DMEM_PATH_RESIDENT_VL=$(MEM_PATH_RESIDENT_VL)
CFLAGS += -DMEM_PATH_GROUP=$(MEM_PATH_GROUP)
CFLAGS += -DMEM_PATH_TRANSPORT_CHECK=$(MEM_PATH_TRANSPORT_CHECK)
CFLAGS += -fno-fast-math
MP_VARIANT := case$(MEM_PATH_CASE)-cache$(MEM_PATH_CACHE)-evict$(MEM_PATH_EVICT_KIB)-pass$(MEM_PATH_EVICT_PASSES)-it$(MEM_PATH_ITERS)-w$(MEM_PATH_WARMUP)-vl$(MEM_PATH_RESIDENT_VL)-g$(MEM_PATH_GROUP)-check$(MEM_PATH_TRANSPORT_CHECK)
DST_DIR := $(CURDIR)/build/obj/$(NAME)/$(MP_VARIANT)
ifneq ($(MEM_PATH_CASE)-$(MEM_PATH_CACHE)-$(MEM_PATH_EVICT_KIB)-$(MEM_PATH_EVICT_PASSES)-$(MEM_PATH_ITERS)-$(MEM_PATH_WARMUP)-$(MEM_PATH_RESIDENT_VL)-$(MEM_PATH_GROUP)-$(MEM_PATH_TRANSPORT_CHECK),0--1-256-2-8-1-128-0-0)
BINARY := $(CURDIR)/build/$(NAME)-$(MP_VARIANT)-$(ARCH)
endif
endif

ifeq ($(NAME),online_softmax_evu_test)
EVU_SOFTMAX_ROWS ?= 32
EVU_SOFTMAX_COLS ?= 256
EVU_SOFTMAX_STRIDE ?= $(EVU_SOFTMAX_COLS)
EVU_SOFTMAX_SCALE ?= 1.0f
EVU_SOFTMAX_FIRST ?= -1
EVU_SOFTMAX_WARMUP ?= 1
EVU_SOFTMAX_CHECK ?= 0
EVU_SOFTMAX_STATE_BATCH ?= 0
EVU_SOFTMAX_REDUCE_VL ?= 128
# The wavefront uses existing m1/E0 operations; incompatible experiments keep
# their original schedule unless the caller explicitly requests otherwise.
EVU_SOFTMAX_PIPELINE ?= $(if $(filter 256-0-128,$(EVU_SOFTMAX_COLS)-$(EVU_SOFTMAX_STATE_BATCH)-$(EVU_SOFTMAX_REDUCE_VL)),1,0)
EVU_SOFTMAX_STATE_LOAD_BATCH ?= 0
EVU_SOFTMAX_DRAIN_DIAG ?= 0
CFLAGS += -DEVU_SOFTMAX_ROWS=$(EVU_SOFTMAX_ROWS) -DEVU_SOFTMAX_COLS=$(EVU_SOFTMAX_COLS) -DEVU_SOFTMAX_STRIDE=$(EVU_SOFTMAX_STRIDE)
CFLAGS += -DEVU_SOFTMAX_SCALE=$(EVU_SOFTMAX_SCALE) -DEVU_SOFTMAX_FIRST=$(EVU_SOFTMAX_FIRST) -DEVU_SOFTMAX_WARMUP=$(EVU_SOFTMAX_WARMUP)
CFLAGS += -DEVU_SOFTMAX_CHECK=$(EVU_SOFTMAX_CHECK)
CFLAGS += -DEVU_SOFTMAX_STATE_BATCH=$(EVU_SOFTMAX_STATE_BATCH) -DEVU_SOFTMAX_REDUCE_VL=$(EVU_SOFTMAX_REDUCE_VL) -DEVU_SOFTMAX_DRAIN_DIAG=$(EVU_SOFTMAX_DRAIN_DIAG)
CFLAGS += -DEVU_SOFTMAX_PIPELINE=$(EVU_SOFTMAX_PIPELINE)
CFLAGS += -DEVU_SOFTMAX_STATE_LOAD_BATCH=$(EVU_SOFTMAX_STATE_LOAD_BATCH)
CFLAGS += -fno-fast-math
OS_VARIANT := r$(EVU_SOFTMAX_ROWS)-c$(EVU_SOFTMAX_COLS)-s$(EVU_SOFTMAX_STRIDE)-scale$(EVU_SOFTMAX_SCALE)-first$(EVU_SOFTMAX_FIRST)-w$(EVU_SOFTMAX_WARMUP)-check$(EVU_SOFTMAX_CHECK)-state$(EVU_SOFTMAX_STATE_BATCH)-red$(EVU_SOFTMAX_REDUCE_VL)-diag$(EVU_SOFTMAX_DRAIN_DIAG)-pipe$(EVU_SOFTMAX_PIPELINE)-loads4$(EVU_SOFTMAX_STATE_LOAD_BATCH)
DST_DIR := $(CURDIR)/build/obj/$(NAME)/$(OS_VARIANT)
ifneq ($(EVU_SOFTMAX_ROWS)-$(EVU_SOFTMAX_COLS)-$(EVU_SOFTMAX_STRIDE)-$(EVU_SOFTMAX_SCALE)-$(EVU_SOFTMAX_FIRST)-$(EVU_SOFTMAX_WARMUP)-$(EVU_SOFTMAX_CHECK)-$(EVU_SOFTMAX_STATE_BATCH)-$(EVU_SOFTMAX_REDUCE_VL)-$(EVU_SOFTMAX_DRAIN_DIAG)-$(EVU_SOFTMAX_PIPELINE)-$(EVU_SOFTMAX_STATE_LOAD_BATCH),32-256-256-1.0f--1-1-0-0-128-0-1-0)
BINARY := $(CURDIR)/build/$(NAME)-$(OS_VARIANT)-$(ARCH)
endif
endif

ifneq ($(filter $(NAME),rmsnorm_nvfp4_evu_test rmsnorm_nvfp4_fused_evu_test),)
EVU_RMS_SAMPLES ?= 1
EVU_RMS_BF16_INPUT ?= 0
EVU_RMS_VERBOSE ?= 0
EVU_RMS_ALPHA ?= 0.002232142857142857f
EVU_RMS_ONLY ?= 0
EVU_RMS_LANE_SUM ?= 1
EVU_RMS_QUANT_RENAME ?= 1
EVU_RMS_QUANT_BANKED ?= 1
EVU_RMS_EPS ?= 1.0e-5f
CFLAGS += -DEVU_RMS_SAMPLES=$(EVU_RMS_SAMPLES) -DEVU_RMS_BF16_INPUT=$(EVU_RMS_BF16_INPUT)
CFLAGS += -DEVU_RMS_VERBOSE=$(EVU_RMS_VERBOSE)
CFLAGS += -DEVU_RMS_ONLY=$(EVU_RMS_ONLY)
CFLAGS += -DEVU_RMS_LANE_SUM=$(EVU_RMS_LANE_SUM) -DEVU_RMS_QUANT_RENAME=$(EVU_RMS_QUANT_RENAME)
CFLAGS += -DEVU_RMS_QUANT_BANKED=$(EVU_RMS_QUANT_BANKED)
CFLAGS += -DEVU_RMS_EPS=$(EVU_RMS_EPS) -DEVU_RMS_ALPHA=$(EVU_RMS_ALPHA)
CFLAGS += -fno-fast-math
RN_VARIANT := batch16-v11-lane$(EVU_RMS_LANE_SUM)-rename$(EVU_RMS_QUANT_RENAME)-bank$(EVU_RMS_QUANT_BANKED)-only$(EVU_RMS_ONLY)-n$(EVU_RMS_SAMPLES)-bf$(EVU_RMS_BF16_INPUT)-e$(EVU_RMS_EPS)-a$(EVU_RMS_ALPHA)
ifeq ($(NAME),rmsnorm_nvfp4_fused_evu_test)
EVU_RMS_QUANT_DIRECT_FIRST ?= 1
EVU_RMS_QUANT_DIRECT_MAXIMA ?= 1
EVU_RMS_QUANT_SCALAR_FIRST ?= 1
EVU_RMS_FUSED_BLOCK ?= $(if $(filter 1-1-1-1-1,$(EVU_RMS_QUANT_BANKED)-$(EVU_RMS_QUANT_RENAME)-$(EVU_RMS_QUANT_DIRECT_FIRST)-$(EVU_RMS_QUANT_DIRECT_MAXIMA)-$(EVU_RMS_QUANT_SCALAR_FIRST)),1,0)
CFLAGS += -DEVU_RMS_FUSED_BLOCK=$(EVU_RMS_FUSED_BLOCK)
CFLAGS += -DEVU_RMS_QUANT_DIRECT_FIRST=$(EVU_RMS_QUANT_DIRECT_FIRST)
CFLAGS += -DEVU_RMS_QUANT_DIRECT_MAXIMA=$(EVU_RMS_QUANT_DIRECT_MAXIMA)
CFLAGS += -DEVU_RMS_QUANT_SCALAR_FIRST=$(EVU_RMS_QUANT_SCALAR_FIRST)
RN_VARIANT := $(RN_VARIANT)-first$(EVU_RMS_QUANT_DIRECT_FIRST)-max$(EVU_RMS_QUANT_DIRECT_MAXIMA)-scalar$(EVU_RMS_QUANT_SCALAR_FIRST)-block$(EVU_RMS_FUSED_BLOCK)
ifneq ($(EVU_RMS_QUANT_DIRECT_FIRST)-$(EVU_RMS_QUANT_DIRECT_MAXIMA)-$(EVU_RMS_QUANT_SCALAR_FIRST)-$(EVU_RMS_FUSED_BLOCK),1-1-1-1)
BINARY := $(CURDIR)/build/$(NAME)-$(RN_VARIANT)-$(ARCH)
endif
endif
ifneq ($(EVU_RMS_VERBOSE),0)
RN_VARIANT := $(RN_VARIANT)-verbose$(EVU_RMS_VERBOSE)
endif
DST_DIR := $(CURDIR)/build/obj/$(NAME)/$(RN_VARIANT)
ifneq ($(EVU_RMS_SAMPLES)-$(EVU_RMS_BF16_INPUT)-$(EVU_RMS_EPS)-$(EVU_RMS_VERBOSE)-$(EVU_RMS_ALPHA)-$(EVU_RMS_ONLY)-$(EVU_RMS_LANE_SUM)-$(EVU_RMS_QUANT_RENAME)-$(EVU_RMS_QUANT_BANKED),1-0-1.0e-5f-0-0.002232142857142857f-0-1-1-1)
BINARY := $(CURDIR)/build/$(NAME)-$(RN_VARIANT)-$(ARCH)
endif
endif

ifneq ($(filter $(NAME),rmsnorm_nvfp4_tile128x64_evu_test rmsnorm_nvfp4_tile128x64_perf_evu_test),)
EVU_RMS_SAMPLES ?= 1
EVU_RMS_BF16_INPUT ?= 0
EVU_RMS_EPS ?= 1.0e-5f
EVU_RMS_ALPHA ?= 0.002232142857142857f
CFLAGS += -DEVU_RMS_SAMPLES=$(EVU_RMS_SAMPLES) -DEVU_RMS_BF16_INPUT=$(EVU_RMS_BF16_INPUT)
CFLAGS += -DEVU_RMS_EPS=$(EVU_RMS_EPS) -DEVU_RMS_ALPHA=$(EVU_RMS_ALPHA)
CFLAGS += -fno-fast-math
RN_TILE_VARIANT := tile128x64-n$(EVU_RMS_SAMPLES)-bf$(EVU_RMS_BF16_INPUT)-e$(EVU_RMS_EPS)-a$(EVU_RMS_ALPHA)
ifeq ($(NAME),rmsnorm_nvfp4_tile128x64_perf_evu_test)
RN_TILE_VARIANT := $(RN_TILE_VARIANT)-block-quant
endif
DST_DIR := $(CURDIR)/build/obj/$(NAME)/$(RN_TILE_VARIANT)
ifneq ($(EVU_RMS_SAMPLES)-$(EVU_RMS_BF16_INPUT)-$(EVU_RMS_EPS)-$(EVU_RMS_ALPHA),1-0-1.0e-5f-0.002232142857142857f)
BINARY := $(CURDIR)/build/$(NAME)-$(RN_TILE_VARIANT)-$(ARCH)
endif
endif

ifneq ($(filter $(NAME),sync_isolation_evu_test vector_memory_path_evu_test vector_add_evu_test online_softmax_evu_test csr_context_evu_test virtual_memory_evu_test rmsnorm_nvfp4_evu_test rmsnorm_nvfp4_fused_evu_test rmsnorm_nvfp4_tile128x64_evu_test rmsnorm_nvfp4_tile128x64_perf_evu_test rvv_math_evu_test low_precision_evu_test),)
CFLAGS += -fno-tree-vectorize -fno-tree-slp-vectorize
endif

ifneq ($(filter $(NAME),vector_memory_path_evu_test online_softmax_evu_test rmsnorm_nvfp4_evu_test rmsnorm_nvfp4_fused_evu_test rmsnorm_nvfp4_tile128x64_evu_test rmsnorm_nvfp4_tile128x64_perf_evu_test),)
CFLAGS += -ffp-contract=off
endif

include $(AM_HOME)/Makefile.app
