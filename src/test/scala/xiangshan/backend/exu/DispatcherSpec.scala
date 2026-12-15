package xiangshan.backend.exu

import chisel3._
import chiseltest._
import org.chipsalliance.cde.config.{Config, Parameters}
import org.scalatest.flatspec.AnyFlatSpec
import utility.{LogUtilsOptions, LogUtilsOptionsKey}

class DispatcherSpec extends AnyFlatSpec with ChiselScalatestTester {
  private implicit val params: Parameters = new Config((_, _, _) => {
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
  })

  behavior of "Dispatcher"

  it should "accept an instruction when only its selected functional unit is ready" in {
    test(new Dispatcher(UInt(8.W), 2, (bits: UInt) => Seq(!bits(0), bits(0)))) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.poke(0x2a.U) // Low bit selects FU 0.
      dut.io.out(0).ready.poke(true.B)
      dut.io.out(1).ready.poke(false.B)

      dut.io.out(0).valid.expect(true.B)
      dut.io.out(0).bits.expect(0x2a.U)
      dut.io.out(1).valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      dut.io.in.bits.poke(0x2b.U) // Low bit selects FU 1, which is stalled.
      dut.io.out(0).valid.expect(false.B)
      dut.io.out(1).valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()

      dut.io.out(0).ready.poke(false.B)
      dut.io.out(1).ready.poke(true.B)
      dut.io.out(0).valid.expect(false.B)
      dut.io.out(1).valid.expect(true.B)
      dut.io.out(1).bits.expect(0x2b.U)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
    }
  }
}
