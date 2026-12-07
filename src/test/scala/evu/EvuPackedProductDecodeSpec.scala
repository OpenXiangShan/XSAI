package evu

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.evu.EvuLowPrecision
import xiangshan.evu.common.{OPIFunct6, VectorConsts}
import xiangshan.evu.exu.{FPPackedE4M3ProductFactory, ShiftPipeFactory}
import xiangshan.evu.insns.{F3, F6, SEW, VectorInstruction}

private class PackedProductDecodeProbe extends Module {
  val io = IO(new Bundle {
    val f6 = Input(UInt(6.W))
    val sew = Input(UInt(2.W))
    val shift = Output(Bool())
    val product = Output(Bool())
    val lowp = Output(Bool())
    val src = Output(UInt(2.W))
    val dst = Output(UInt(2.W))
  })
  def matches(i: VectorInstruction): Bool =
    i.lookup(F6) === io.f6 && i.lookup(F3) === VectorConsts.OPIVV && i.lookup(SEW) === io.sew
  io.shift := ShiftPipeFactory.wideNarrowInsns.map(matches).reduce(_ || _)
  io.product := FPPackedE4M3ProductFactory.insns.map(matches).reduce(_ || _)
  io.lowp := EvuLowPrecision.backend(VectorConsts.OPIVV, io.f6, 4.U)
  io.src := Mux(io.lowp, EvuLowPrecision.sourceEew(io.f6, 4.U), io.sew)
  // The ordinary WSLL destination is one width larger than either source.
  io.dst := Mux(io.lowp, EvuLowPrecision.destinationEew(io.f6, 4.U), io.sew + 1.U)
}

class EvuPackedProductDecodeSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "keep narrow WSLL independent of the packed product's register widths" in {
    test(new PackedProductDecodeProbe) { d =>
      d.io.f6.poke(OPIFunct6.wsll.litValue.U)
      for (sew <- 0 to 1) {
        d.io.sew.poke(sew.U)
        d.io.shift.expect(true.B)
        d.io.product.expect(false.B)
        d.io.lowp.expect(false.B)
        d.io.src.expect(sew.U)
        d.io.dst.expect((sew + 1).U)
      }
      d.io.f6.poke(EvuLowPrecision.packedProductFunct6.U)
      d.io.sew.poke(2.U)
      d.io.product.expect(true.B)
      d.io.shift.expect(false.B)
      d.io.lowp.expect(true.B)
      d.io.src.expect(0.U)
      d.io.dst.expect(2.U)
    }
  }
}
