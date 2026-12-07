package xiangshan.evu.area

import xiangshan.evu.{EvuParams, EvuSaturnParams}
import xiangshan.evu.common.VectorParams

/** Shared export configuration matching EvuTop's unified-command backend. */
object EvuSynthesisConfig {
  val revision = "production_div2_amax_v2"

  def vectorParams(ep: EvuParams): VectorParams = EvuSaturnParams.vectorParams(
    ep,
    unifiedCommands = true,
    debugVrf = false,
    diagnosticCounters = false
  )

  def manifest(ep: EvuParams, vp: VectorParams): ujson.Obj = ujson.Obj(
    "export_revision" -> revision,
    "vlen_bits" -> ep.vlenBits, "dlen_bits" -> ep.dlenBits, "mlen_bits" -> ep.mlenBits,
    "lanes" -> ep.lanes, "elen_bits" -> 32, "vat_bits" -> vp.vatSz,
    "command_depth" -> ep.commandDepth, "external_command_tags" -> vp.externalCommandTags,
    "split_fp_issue" -> ep.splitFpIssue,
    "segmented_imul" -> vp.useSegmentedIMul, "segmented_fma" -> vp.useSegmentedFPFMA,
    "parallel_fp32_div" -> vp.parallelFp32Div, "fp32_minmax_tree" -> vp.fp32MinMaxTree,
    "single_group_minmax" -> vp.singleGroupMinMax, "slide_prefetch" -> vp.slidePrefetch,
    "external_conversion_operands" -> vp.externalConversionOperands,
    "fp32_div_two_bits_per_cycle" -> vp.parallelFp32Div,
    "extended_result_forwarding" -> vp.extendedResultForwarding,
    "short_result_forwarding" -> vp.shortResultForwarding,
    "difftest" -> false, "debug_vrf" -> false, "diagnostic_counters" -> false,
    "added_wrapper_registers" -> false, "vrf_included" -> false)
}
