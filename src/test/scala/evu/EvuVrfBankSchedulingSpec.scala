package evu

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.TreadleBackendAnnotation
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tile.CoreModule
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import xiangshan.evu.adapter.EvuVectorParameters
import xiangshan.evu.backend.RegisterReadXbar
import xiangshan.evu.common._

class EvuVrfReadBankHarness(implicit p: Parameters) extends CoreModule()(p) with HasVectorParams {
  val io = IO(new Bundle {
    val requests = Vec(2, Flipped(Decoupled(new VectorReadReq)))
    val grants = Output(Vec(vParams.vrfBanking, Bool()))
    val grantedEg = Output(Vec(vParams.vrfBanking, UInt(log2Ceil(egsTotal).W)))
  })

  val xbar = Module(new RegisterReadXbar(2, vParams.vrfBanking))
  for (client <- 0 until 2) {
    xbar.io.in(client).req.valid := io.requests(client).valid
    xbar.io.in(client).req.bits := io.requests(client).bits
    xbar.io.in(client).speculative := false.B
    io.requests(client).ready := xbar.io.in(client).req.ready
  }
  for (bank <- 0 until vParams.vrfBanking) {
    xbar.io.out(bank).req.ready := true.B
    xbar.io.out(bank).resp.valid := false.B
    xbar.io.out(bank).resp.bits := 0.U
    io.grants(bank) := xbar.io.out(bank).req.fire
    io.grantedEg(bank) := xbar.io.out(bank).req.bits.eg
  }
}

class EvuVrfBankSchedulingSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  private val base = Parameters.empty.alterPartial {
    case MonitorsEnabled => false
    case freechips.rocketchip.tile.XLen => 64
    case freechips.rocketchip.tile.MaxHartIdBits => 1
    case freechips.rocketchip.rocket.PgLevels => 3
  }
  private implicit val p: Parameters = EvuVectorParameters(
    base,
    4096,
    512,
    512,
    VectorParams.lgvParams.copy(vrfBanking = 4)
  )

  behavior of "EVU VRF bank-aware read arbitration"

  it should "grant independent banks concurrently" in {
    test(new EvuVrfReadBankHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      for (client <- 0 until 2) {
        dut.io.requests(client).valid.poke(true.B)
        dut.io.requests(client).bits.oldest.poke(false.B)
        dut.io.requests(client).bits.lastOperand.poke(false.B)
      }
      dut.io.requests(0).bits.eg.poke(0.U) // bank 0
      dut.io.requests(1).bits.eg.poke(1.U) // bank 1

      dut.io.requests(0).ready.expect(true.B)
      dut.io.requests(1).ready.expect(true.B)
      dut.io.grants(0).expect(true.B)
      dut.io.grants(1).expect(true.B)
    }
  }

  it should "serialize different rows in one bank and grant the waiting request next" in {
    test(new EvuVrfReadBankHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      for (client <- 0 until 2) {
        dut.io.requests(client).valid.poke(true.B)
        dut.io.requests(client).bits.oldest.poke(false.B)
        dut.io.requests(client).bits.lastOperand.poke(false.B)
      }
      dut.io.requests(0).bits.eg.poke(0.U) // bank 0, row 0
      dut.io.requests(1).bits.eg.poke(4.U) // bank 0, row 1

      val first = (0 until 2).find(i => dut.io.requests(i).ready.peek().litToBoolean).get
      dut.io.grants(0).expect(true.B)
      dut.io.requests(1 - first).ready.expect(false.B)
      dut.io.requests(first).valid.poke(false.B)
      dut.clock.step()

      dut.io.requests(1 - first).ready.expect(true.B)
      dut.io.grants(0).expect(true.B)
    }
  }
}
