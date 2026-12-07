package evu

// NEMU's evu-ref-test --bf16-arithmetic records both packed sources, per-op
// flags and all bytes of v8..v11 after execution. Each record starts at vd=0xa5.
class EvuBF16ArithmeticDifftestSpec extends EvuRvvMathDifftestSpec {
  override def traceEnvironment: String = "EVU_BF16_ARITHMETIC_TRACE"
  override def expectedRecords: Int = 2 * 2 * 8 // operations, input patterns, vector lengths
}
