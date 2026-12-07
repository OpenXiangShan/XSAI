#include <klib.h>
#include "r4_close_dispatch.h"
#define ALIGN __attribute__((aligned(64)))
#include "fixture.h"
#include "raw_fixture.h"

static xv_projection_scratch scratch;
static uint16_t result[8][128] ALIGN;
static float raw[8 * 128] ALIGN;
typedef union {
  float f;
  uint32_t u;
} fp32_word;

static inline uint64_t ticks(void) {
  uint64_t value;
  __asm__ volatile("rdcycle %0" : "=r"(value) :: "memory");
  return value;
}
static const struct {
  unsigned m, n, k;
  enum xv_fp8_endpoint endpoint;
  unsigned matrix_allowed, measured;
} cases[] = {{1, 4, 128, XV_RAW_FP32, 1, 1},       {8, 4, 128, XV_RAW_FP32, 1, 1},
             {1, 4, 3072, XV_PROJECT_BF16, 1, 1},  {1, 12, 3072, XV_PROJECT_BF16, 1, 1},
             {1, 12, 3072, XV_PROJECT_BF16, 0, 1}, {1, 4, 3072, XV_RESIDUAL_BF16, 1, 1},
             {8, 4, 128, XV_RESIDUAL_BF16, 1, 1},  {2, 1, 384, XV_PROJECT_BF16, 1, 0},
             {1, 25, 3072, XV_PROJECT_BF16, 1, 1}, {1, 26, 3072, XV_PROJECT_BF16, 1, 1},
             {1, 26, 3072, XV_RESIDUAL_BF16, 0, 1}, {1, 128, 3072, XV_RESIDUAL_BF16, 1, 1}};

__attribute__((used, noinline)) static int run(void) {
  unsigned errors = 0, words = 0;
  xv_fp8_tile_plan plan;
  errors += !xv_prepare_fp8_tile(&plan, 3, 1, 128, XV_PROJECT_BF16, 3072, 128, 1);
  errors += !xv_prepare_fp8_tile(&plan, 1, 129, 128, XV_PROJECT_BF16, 3072, 128, 1);
  errors += !xv_prepare_fp8_tile(&plan, 1, 1, 256, XV_RAW_FP32, 3072, 128, 1);
  errors += xv_prepare_fp8_tile(&plan, 8, 4, 128, XV_RAW_FP32, 256, 128, 1) != 0 || plan.measured;
  errors += xv_prepare_fp8_tile(&plan, 8, 4, 128, XV_RAW_FP32, 128, 128, 0) != 0 || plan.measured ||
            plan.route != XV_EXPANDED;
  for (unsigned i = 0; i < sizeof(cases) / sizeof(cases[0]); ++i) {
    unsigned m = cases[i].m, n = cases[i].n, k = cases[i].k;
    if (i >= 8 && !(XV_CSR_READ(XV_EVCAP) & XV_CAP_PACKED_E4M3_MUL)) continue;
#ifdef R4_CLOSE_MAX_M
    if (m > R4_CLOSE_MAX_M) continue;
#endif
    unsigned input_stride = cases[i].endpoint == XV_RAW_FP32 ? 128 : 3072;
    unsigned policy = XV_FP8_MATCHED_PROFILE | (cases[i].matrix_allowed ? XV_FP8_ALLOW_MATRIX : 0);
    uint64_t start = ticks();
    if (xv_prepare_fp8_tile(&plan, m, n, k, cases[i].endpoint, input_stride, 128, policy)) return 1;
    uint64_t plan_cycles = ticks() - start, execution_cycles;
    errors += plan.measured != cases[i].measured || (!cases[i].matrix_allowed && plan.route == XV_CUTE);
    if (i >= 8)
      errors += plan.route != ((cases[i].matrix_allowed && n >= 26) ? XV_CUTE : XV_PACKED);
    errors += !plan.measured && plan.route != XV_EXPANDED;
    if (cases[i].endpoint == XV_RAW_FP32) {
      xv_fp8_raw_output tile = {scratch.activation, raw, scales};
      start = ticks();
      errors += xv_execute_fp8_raw(&plan, &raw_input[0][0], &raw_weight[0][0], &tile) != 0;
      execution_cycles = ticks() - start;
      for (unsigned r = 0; r < m; ++r) {
        fp32_word scale = {.f = tile.activation[r].block.scale};
        fp32_word weight_scale = {.u = *tile.weight_scale};
        errors += scale.u != raw_scale[r];
        for (unsigned c = 0; c < n; ++c) {
          fp32_word value = {.f = tile.partial[r * 128 + c]};
          errors += value.u != raw_gold[plan.route == XV_CUTE][r][c];
          fp32_word scaled = {.f = (value.f * scale.f) * weight_scale.f};
          uint32_t rounded = (scaled.u + 0x7fffu + ((scaled.u >> 16) & 1)) >> 16;
          errors += rounded != gold[plan.route == XV_CUTE][0][r][0][c];
        }
      }
    } else {
      unsigned add = cases[i].endpoint == XV_RESIDUAL_BF16;
      start = ticks();
      errors += xv_execute_fp8_projection(&plan, &input[0][0][0], &weight[0][0][0], scales,
                                          add ? &residual[0][0] : 0, &result[0][0], &scratch) != 0;
      execution_cycles = ticks() - start;
      for (unsigned r = 0; r < m; ++r)
        for (unsigned c = 0; c < n; ++c)
          errors += result[r][c] != gold[plan.route == XV_CUTE][add][r][k / 128 - 1][c];
    }
    words += m * n;
    printf("[SELECT] case=%u path=%u measured=%u words=%u errors=%u plan=%lu execute=%lu\n", i,
           (unsigned)plan.route, plan.measured, m * n, errors, plan_cycles, execution_cycles);
  }
  printf("[SELECT] total=%u %s table_bytes=%u\n", words, errors ? "FAIL" : "PASS",
         (unsigned)sizeof(xv_fp8_routes));
  return errors != 0;
}
__attribute__((naked)) int main(void) {
  __asm__ volatile("li t0,0x2002200\n csrs mstatus,t0\n li t0,9\n csrw 0xbc8,t0\n tail run");
}
