package evu

import chisel3._
import chiseltest._
import chiseltest.simulator.TreadleBackendAnnotation
import freechips.rocketchip.diplomacy.{DisableMonitors, LazyModule}
import freechips.rocketchip.tile.TileVisibilityNodeKey
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.evu.{EvuParams, EvuSaturnParams}
import xiangshan.evu.adapter.EvuVectorParameters
import xiangshan.evu.area.{EvuAreaMain, EvuAreaTop}
import xiangshan.evu.mem.LoadOrderBuffer

class EvuLoadOrderBufferSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LOAD return ordering"

  for (depth <- Seq(32, 16)) {
    it should s"drain out-of-order replies with 32 order slots and $depth data slots" in {
      val ep = EvuParams(enable = true, loadResponseDepth = depth)
      val vp = EvuSaturnParams.vectorParams(ep, unifiedCommands = true, debugVrf = false, diagnosticCounters = false)
      assert(vp.vlifqEntries == 32 && vp.vlrobEntries == depth)
      val base = EvuAreaMain.parameters
      val area = DisableMonitors { local => LazyModule(new EvuAreaTop(ep)(local)) }(base)
      implicit val p: Parameters = EvuVectorParameters(base.alterPartial {
        case TileVisibilityNodeKey => area.evu.visibilityNode
      }, ep.vlenBits, ep.dlenBits, ep.mlenBits, vp)

      test(new LoadOrderBuffer(vp.vlifqEntries, vp.vlrobEntries)).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        val reserve = dut.io.reserve
        val push = dut.io.push
        val deq = dut.io.deq
        val entry = dut.io.entry
        reserve.ready.poke(false.B)
        push.valid.poke(false.B)
        push.bits.tag.poke(0.U)
        push.bits.data.poke(0.U)
        deq.ready.poke(false.B)
        entry.head.poke(0.U)
        entry.tail.poke(1.U)
        entry.last.poke(false.B)
        entry.lsiq_id.poke(0.U)

        def reserveTag(tag: Int, masked: Boolean = false): Unit = {
          entry.masked.poke(masked.B)
          entry.page_offset.poke(tag.U)
          reserve.valid.expect(true.B)
          reserve.bits.expect(tag.U)
          reserve.ready.poke(true.B)
          dut.clock.step()
          reserve.ready.poke(false.B)
        }
        def presentResponse(tag: Int): Unit = {
          push.bits.tag.poke(tag.U)
          push.bits.data.poke((0x100 + tag).U)
          push.valid.poke(true.B)
          push.ready.expect(true.B)
        }
        for (tag <- 0 until depth) { reserveTag(tag) }
        entry.masked.poke(false.B)
        reserve.valid.expect(false.B)
        if (depth < 32) {
          reserveTag(depth, masked = true)
          entry.masked.poke(false.B)
          reserve.valid.expect(false.B)
        }

        for (tag <- (1 until depth).reverse) {
          presentResponse(tag)
          deq.valid.expect(false.B)
          dut.clock.step()
        }
        presentResponse(0)
        deq.valid.expect(true.B)
        dut.io.deq_data.expect(0x100.U)
        deq.ready.poke(true.B)
        reserve.valid.expect(false.B)
        dut.clock.step()
        push.valid.poke(false.B)
        for (tag <- 1 until depth) {
          deq.valid.expect(true.B)
          deq.bits.page_offset.expect(tag.U)
          dut.io.deq_data.expect((0x100 + tag).U)
          if (tag == 1 && depth < 32) reserveTag(depth + 1)
          else dut.clock.step()
        }
        if (depth < 32) {
          deq.valid.expect(true.B)
          deq.bits.masked.expect(true.B)
          dut.clock.step()
          deq.valid.expect(false.B)
          presentResponse(depth + 1)
          deq.valid.expect(true.B)
          deq.bits.masked.expect(false.B)
          dut.io.deq_data.expect((0x101 + depth).U)
          dut.clock.step()
          push.valid.poke(false.B)
        }
        dut.io.busy.expect(false.B)
        deq.valid.expect(false.B)
      }
    }
  }
}
