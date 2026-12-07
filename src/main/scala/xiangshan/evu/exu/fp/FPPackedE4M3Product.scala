package xiangshan.evu.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.evu.EvuLowPrecision
import xiangshan.evu.insns.VectorInstruction
import yunsuan.vector.lowparith.PackedE4M3Product

case object FPPackedE4M3ProductFactory extends FunctionalUnitFactory {
  val latency = 2
  def insns: Seq[VectorInstruction] = EvuLowPrecision.entries.filter(_.opcode == EvuLowPrecision.packedProductOpcode)
    .map(e => new LowPrecisionInstruction(e).pipelined(latency))
  def generate(implicit p: Parameters): FPPackedE4M3Product = new FPPackedE4M3Product
}

class FPPackedE4M3Product(implicit p: Parameters) extends PipelinedFunctionalUnit(FPPackedE4M3ProductFactory.latency) {
  require(dLen == 512)
  private val op = io.iss.op
  private val product = Module(new PackedE4M3Product(16))
  private def group(source: UInt): UInt = source.asTypeOf(Vec(4, UInt(128.W)))(op.eidx(5, 4))
  product.io.flush := reset.asBool
  product.io.in.valid := io.iss.valid
  product.io.in.bits.a := group(op.rvs2_data)
  product.io.in.bits.b := group(op.rvs1_data)
  product.io.in.bits.active := VecInit((0 until 16).map(i => op.eidx +& i.U < op.vl)).asUInt
  product.io.in.bits.tag := op.wvd_eg
  product.io.out.ready := true.B
  private val reserved = io.pipe(depth - 1)
  when(!reset.asBool) {
    assert(product.io.out.valid === reserved.valid)
    when(reserved.valid) { assert(product.io.out.bits.tag === reserved.bits.wvd_eg) }
  }
  io.write.valid := product.io.out.valid
  io.write.bits.eg := product.io.out.bits.tag
  io.write.bits.data := product.io.out.bits.words
  io.write.bits.mask := FillInterleaved(32, product.io.out.bits.active)
  io.set_fflags.valid := product.io.out.valid
  io.set_fflags.bits := product.io.out.bits.flags
  io.set_vxsat := false.B
  io.stall := false.B
  io.scalar_write.valid := false.B
  io.scalar_write.bits := DontCare
}
