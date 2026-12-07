package xiangshan.evu.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.evu.EvuNative
import yunsuan.vector.lowparith.{BlockDotFormat, MatrixBlockDot}

case object FPMatrixBlockDotFactory extends FunctionalUnitFactory {
  def insns = EvuNative.instructions(Set(0))
  def generate(implicit p: Parameters) = new FPMatrixBlockDot
}

/** Family 7 modes 24..26 bind a G32 operand pair and a three-word accumulator.
  * One register group supplies four consecutive eight-pair beats.
  */
class FPMatrixBlockDot(implicit p: Parameters) extends IterativeFunctionalUnit {
  require(dLen == 512 && vParams.matrixOperandFormats)
  private val dot = Module(new MatrixBlockDot(8))
  private val issue = io.iss.op
  private val mode = issue.scalar(15, 8)
  private val metadata = issue.rvd_data.asTypeOf(Vec(dLen / 32, UInt(32.W)))
  dot.io.flush := reset.asBool
  dot.io.cmd.valid := io.iss.valid
  dot.io.cmd.bits.format := MuxLookup(mode, BlockDotFormat.mxInt4)(Seq(
    25.U -> BlockDotFormat.mxE2M3, 26.U -> BlockDotFormat.mxE3M2))
  dot.io.cmd.bits.seed := metadata(0)
  dot.io.cmd.bits.scaleA := metadata(1)(7, 0)
  dot.io.cmd.bits.scaleW := metadata(2)(7, 0)
  io.stall := valid || !dot.io.cmd.ready

  private val beat = RegInit(0.U(2.W))
  private def chunk(data: UInt): UInt = {
    val bytes = data(255, 0).asTypeOf(Vec(4, UInt(64.W)))
    val nibbles = data(127, 0).asTypeOf(Vec(4, UInt(32.W)))
    Mux(op.scalar(15, 8) === 24.U, nibbles(beat), bytes(beat))
  }
  dot.io.in.valid := valid
  dot.io.in.bits.a := chunk(op.rvs2_data)
  dot.io.in.bits.w := chunk(op.rvs1_data)
  dot.io.in.bits.mask := "hff".U
  when(io.iss.valid) { beat := 0.U }.elsewhen(dot.io.in.fire) { beat := beat + 1.U }

  io.write.valid := valid && dot.io.out.valid
  io.write.bits.eg := op.wvd_eg
  io.write.bits.data := dot.io.out.bits.data
  io.write.bits.mask := "hffffffff".U
  dot.io.out.ready := valid && io.write.ready
  io.acc := false.B
  io.tail := op.tail
  io.hazard.valid := valid
  io.hazard.bits.eg := op.wvd_eg
  io.hazard.bits.vat := op.vat
  last := io.write.fire
  io.set_fflags.valid := dot.io.out.fire
  io.set_fflags.bits := dot.io.out.bits.fflags
  io.set_vxsat := false.B
  io.scalar_write.valid := false.B
  io.scalar_write.bits := DontCare
}
