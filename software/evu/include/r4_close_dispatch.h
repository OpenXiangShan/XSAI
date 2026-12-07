#ifndef R4_CLOSE_DISPATCH_H
#define R4_CLOSE_DISPATCH_H
#include "evu_fp8_decode.h"
#include "evu_fp8_matrix_tiles.h"
#ifdef R4_CLOSE_CALIBRATION_TABLE
#include "r4_close_profiled_routes.h"
#else
#include "r4_close_routes.h"
#endif

enum xv_fp8_endpoint { XV_RAW_FP32, XV_PROJECT_BF16, XV_RESIDUAL_BF16 };
enum xv_fp8_policy { XV_FP8_MATCHED_PROFILE = 1, XV_FP8_ALLOW_MATRIX = 2 };
typedef struct {
  unsigned rows, columns, groups, input_stride, output_stride;
  enum xv_fp8_endpoint endpoint;
  enum xv_projection_route route;
  unsigned measured;
} xv_fp8_tile_plan;

/* A custom calibration opts in when it supplies the four-column measurements. */
static inline int xv_fp8_decode_profile(const xv_fp8_tile_plan *plan) {
#if defined(XV_FP8_DECODE4_PROFILE) && XV_FP8_DECODE4_PROFILE
  return plan->rows == 1 && plan->groups == 24 && plan->endpoint != XV_RAW_FP32 &&
         (plan->columns <= 28 || plan->columns == 32 || plan->columns == 128);
#else
  (void)plan;
  return 0;
#endif
}

/* The downstream reader uses the published activation[r].block.scale and
 * the prepacked FP32 weight scale at its original address. */
typedef struct {
  xv_qwen_activation_row *activation;
  float *partial;
  const uint32_t *weight_scale;
} xv_fp8_raw_output;

/* Prepare once for a run of identically shaped tiles. MATCHED_PROFILE is set
 * by software for the calibrated hardware build. EVCAP does not describe
 * memory timing or VRF layout. ALLOW_MATRIX means the context owns CUTE and
 * accepts its ReducePE arithmetic. With it clear, packed and expanded use
 * the same FP32 reduction order. The table
 * orders the routes by complete warm-ROI cycles; capability filtering takes
 * the highest-ranked usable one. Unmeasured shapes use expanded EVU.
 */
static inline int xv_prepare_fp8_tile(xv_fp8_tile_plan *plan, unsigned m, unsigned n, unsigned k,
                                      enum xv_fp8_endpoint endpoint, unsigned input_stride,
                                      unsigned output_stride, unsigned policy) {
  if (!plan || !(m == 1 || m == 2 || m == 4 || m == 8) || !n || n > 128 || !k || k % 128 ||
      (unsigned)endpoint > XV_RESIDUAL_BF16 || input_stride < k || output_stride < n ||
      (endpoint == XV_RAW_FP32 && (k != 128 || output_stride != 128)) || !xv_qwen_fp8_supported())
    return -1;
  uint64_t caps = XV_CSR_READ(XV_EVCAP);
  if (endpoint == XV_RESIDUAL_BF16 && !(caps & XV_CAP_BF16_ARITH)) return -1;
  *plan = (xv_fp8_tile_plan){m, n, k / 128, input_stride, output_stride, endpoint, XV_EXPANDED, 0};
  if (!(policy & XV_FP8_MATCHED_PROFILE)) return 0;
  /* With one row, neither row stride contributes to the address trace. */
  if (m > 1 && (input_stride != (endpoint == XV_RAW_FP32 ? 128 : 3072) || output_stride != 128))
    return 0;
  if ((caps & XV_CAP_PACKED_E4M3_MUL) && xv_fp8_decode_profile(plan)) {
    plan->measured = 1;
    plan->route = ((policy & XV_FP8_ALLOW_MATRIX) && n >= 26) ? XV_CUTE : XV_PACKED;
    return 0;
  }
  for (unsigned i = 0; i < sizeof(xv_fp8_routes) / sizeof(xv_fp8_routes[0]); ++i) {
    const xv_fp8_route_range *rule = &xv_fp8_routes[i];
    if (rule->m != m || rule->groups != k / 128 || rule->endpoint != endpoint ||
        n < rule->first_column_count || n > rule->last_column_count)
      continue;
    plan->measured = 1;
    for (unsigned j = 0; j < 3; ++j) {
      enum xv_projection_route route = (enum xv_projection_route)rule->order[j];
      if ((route == XV_PACKED && !(caps & XV_CAP_PACKED_E4M3_MUL)) ||
          (route == XV_CUTE && !(policy & XV_FP8_ALLOW_MATRIX)))
        continue;
      plan->route = route;
      return 0;
    }
  }
  return 0;
}

static inline int xv_execute_fp8_projection(const xv_fp8_tile_plan *plan, const uint16_t *input,
                                            const uint8_t *weight, const uint32_t *weight_scales,
                                            const uint16_t *residual, uint16_t *output,
                                            xv_projection_scratch *scratch) {
  if (!plan || plan->endpoint == XV_RAW_FP32 || !input || !weight || !weight_scales || !output ||
      !scratch || ((plan->endpoint == XV_RESIDUAL_BF16) != (residual != 0)))
    return -1;
  if (plan->measured && plan->route == XV_PACKED && xv_fp8_decode_profile(plan)) {
    xv_project_fp8_decode(4, plan->columns, plan->groups, input, weight, weight_scales, residual, output);
    return 0;
  }
  xv_project_fp8_tile(plan->route, plan->rows, plan->columns, plan->groups, input, plan->input_stride,
                      weight, weight_scales, residual, output, plan->output_stride, scratch);
  return 0;
}

static inline int xv_execute_fp8_raw(const xv_fp8_tile_plan *plan, const uint16_t *input,
                                     const uint8_t *weight, const xv_fp8_raw_output *output) {
  if (!plan || plan->endpoint != XV_RAW_FP32 || !input || !weight || !output || !output->activation ||
      !output->partial || !output->weight_scale)
    return -1;
  xv_project_fp8_raw_g128(plan->route, plan->rows, plan->columns, input, plan->input_stride, weight,
                          output->activation, output->partial);
  return 0;
}
#endif
