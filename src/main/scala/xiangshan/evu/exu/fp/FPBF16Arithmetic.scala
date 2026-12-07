package xiangshan.evu.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.evu.EvuLowPrecision
import xiangshan.evu.insns.VectorInstruction
import yunsuan.vector.lowparith.BF16Arithmetic

case object FPBF16ArithmeticFactory extends FunctionalUnitFactory {
  val latency = 2
  def insns: Seq[VectorInstruction] = EvuLowPrecision.entries.filter(_.bf16Arithmetic)
    .map(e => new LowPrecisionInstruction(e).pipelined(latency))
  def generate(implicit p: Parameters): FPBF16Arithmetic = new FPBF16Arithmetic
}

/** Both sources and the result occupy the same packed halfword positions.
  * Saturn selects the element groups, accounts for the tail and reserves the return port.
  */
class FPBF16Arithmetic(implicit p: Parameters) extends PipelinedFunctionalUnit(FPBF16ArithmeticFactory.latency) {
  require(dLen % 16 == 0)
  private val lanes = dLen / 16
  private val op = io.iss.op
  private val core = Module(new BF16Arithmetic(lanes, op.wvd_eg.getWidth))
  core.io.flush := reset.asBool // The EVU backend includes command flush in Saturn's reset.
  core.io.in.valid := io.iss.valid
  core.io.in.bits.a := op.rvs2_data.asTypeOf(Vec(lanes, UInt(16.W)))
  core.io.in.bits.b := op.rvs1_data.asTypeOf(Vec(lanes, UInt(16.W)))
  core.io.in.bits.mul := op.funct6 === EvuLowPrecision.bf16MulFunct6.U
  core.io.in.bits.active := VecInit((0 until lanes).map(i => op.wmask(2 * i))).asUInt
  core.io.in.bits.tag := op.wvd_eg

  private val reserved = io.pipe(depth - 1)
  when(!reset.asBool) {
    assert(core.io.out.valid === reserved.valid, "BF16 result missed its reserved writeback cycle")
    when(reserved.valid) { assert(core.io.out.bits.tag === reserved.bits.wvd_eg) }
  }
  io.write.valid := core.io.out.valid
  io.write.bits.eg := core.io.out.bits.tag
  io.write.bits.data := core.io.out.bits.result.asUInt
  io.write.bits.mask := FillInterleaved(16, core.io.out.bits.active)
  io.set_fflags.valid := core.io.out.valid
  io.set_fflags.bits := core.io.out.bits.flags
  io.set_vxsat := false.B
  io.stall := false.B
  io.scalar_write.valid := false.B
  io.scalar_write.bits := DontCare
}
