package xiangshan.evu.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.evu.EvuNative
import yunsuan.vector.cvt.MatrixOperandConvert

case object FPMatrixOperandFactory extends FunctionalUnitFactory {
  def insns = EvuNative.instructions(Set(7))
  def generate(implicit p: Parameters) = new FPMatrixOperand
}

/** One conversion lane serves one held register group. Saturn grants a single
  * packed write after the last active element returns from the lane.
  */
class FPMatrixOperand(implicit p: Parameters) extends IterativeFunctionalUnit {
  require(dLen == 512 && vParams.matrixOperandFormats)
  private val cvt = Module(new MatrixOperandConvert)
  private val count = op.scalar(20, 16) // logical VL, 1..16
  private val descriptor = op.scalar(15, 8)
  private val mode = Mux(descriptor >= 27.U, Mux(descriptor === 27.U, 8.U, 9.U), descriptor(2, 0))
  private val decode = mode(1) || mode === 9.U
  private val fp6 = mode(2)
  private val issued = RegInit(0.U(5.W))
  private val index = issued(3, 0)
  private val words = op.rvs2_data.asTypeOf(Vec(16, UInt(32.W)))
  private val bytes = op.rvs2_data(127, 0).asTypeOf(Vec(16, UInt(8.W)))
  private val nibbles = op.rvs2_data(63, 0).asTypeOf(Vec(16, UInt(4.W)))
  cvt.io.fire := valid && issued < count
  cvt.io.mode := mode
  cvt.io.src := Mux(decode, Mux(fp6, bytes(index), nibbles(index)), words(index))
  cvt.io.factor := op.rvs1_data(7, 0)

  private val returned = RegNext(cvt.io.fire, false.B)
  private val destIndex = RegEnable(index, cvt.io.fire)
  private val results = Reg(Vec(16, UInt(32.W)))
  private val flags = RegInit(0.U(5.W))
  private val ready = RegInit(false.B)
  when(io.iss.valid) {
    issued := 0.U
    flags := 0.U
    ready := false.B
  }
  when(cvt.io.fire) { issued := issued + 1.U }
  when(returned) {
    results(destIndex) := cvt.io.result
    flags := flags | cvt.io.fflags
    when(destIndex +& 1.U === count) { ready := true.B }
  }

  // VRF write enables are bytes. For an odd nibble count the final enabled
  // byte also contains one inactive lane, which comes from old VD.
  private val old = op.rvd_data(63, 0).asTypeOf(Vec(16, UInt(4.W)))
  private val packed4 = VecInit((0 until 16).map(i => Mux(i.U < count, results(i)(3, 0), old(i)))).asUInt
  private val packed6 = VecInit(results.map(_(7, 0))).asUInt
  private val writeBytes = Mux(decode, count << 2, Mux(fp6, count, (count +& 1.U) >> 1))
  private val mask = VecInit((0 until dLenB).map(i => i.U < writeBytes)).asUInt
  io.write.valid := valid && ready
  io.write.bits.eg := op.wvd_eg
  io.write.bits.data := Mux(decode, results.asUInt, Mux(fp6, packed6, packed4))
  io.write.bits.mask := FillInterleaved(8, mask)
  io.stall := valid
  io.tail := op.tail
  io.acc := false.B
  io.hazard.valid := valid
  io.hazard.bits.eg := op.wvd_eg
  io.hazard.bits.vat := op.vat
  io.set_fflags.valid := io.write.fire
  io.set_fflags.bits := flags
  io.set_vxsat := false.B
  io.scalar_write.valid := false.B
  io.scalar_write.bits := DontCare
  last := io.write.fire
}
