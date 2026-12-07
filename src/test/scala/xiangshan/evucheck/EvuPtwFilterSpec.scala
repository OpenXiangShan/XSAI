package xiangshan.evucheck

import chisel3._
import chiseltest._
import chiseltest.simulator.TreadleBackendAnnotation
import circt.stage.ChiselStage
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import top.ArgParser
import xiangshan.{XSCoreParamsKey, XSTileKey}
import xiangshan.cache.mmu.PTWNewFilter

class EvuPtwFilterSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "EVU shared page-table walker"

  private def parameters(enableEvu: Boolean): Parameters = {
    val name = if (enableEvu) "DefaultExternalVectorMatrixConfig" else "DefaultMatrixConfig"
    val (base, _, _) = ArgParser.parse(Array("--config", name,
      "--disable-perf", "--disable-alwaysdb"))
    base.alterPartial { case XSCoreParamsKey => base(XSTileKey).head }
  }

  for (enableEvu <- Seq(false, true)) {
    it should s"elaborate the production PTW filter with EVU enabled=$enableEvu" in {
      implicit val p: Parameters = parameters(enableEvu)
      val core = p(XSCoreParamsKey)
      val width = core.backendParams.LdExuCnt + 1 + core.backendParams.StaCnt + 2 +
        (if (enableEvu) 1 else 0)
      val circuit = ChiselStage.emitCHIRRTL(new PTWNewFilter(width,
        core.l2tlbParameters.dfilterSize, core.ldtlbParameters.fenceDelay))
      circuit should include ("module PTWNewFilter")
    }
  }

  it should "route concurrent EVU, scalar, matrix, store and prefetch misses to their DTLBs" in {
    implicit val p: Parameters = parameters(enableEvu = true)
    val core = p(XSCoreParamsKey)
    val backend = core.backendParams
    val matrix = backend.LduCnt + backend.HyuCnt
    val stream = backend.LdExuCnt
    val evu = stream + 1
    val store = evu + 1
    val prefetch = store + backend.StaCnt
    val width = prefetch + 2
    test(new PTWNewFilter(width, core.l2tlbParameters.dfilterSize, core.ldtlbParameters.fenceDelay))
      .withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        val io = dut.io
        io.ptw.req.head.ready.poke(true.B)
        io.ptw.resp.valid.poke(false.B)
        io.tlb.resp.ready.poke(true.B)
        io.tlb.req.foreach(_.valid.poke(false.B))
        dut.clock.step()

        def request(port: Int, vpn: Int, getGpa: Boolean): Unit = {
          val req = io.tlb.req(port)
          req.valid.poke(true.B)
          req.bits.vpn.poke(vpn.U)
          req.bits.s2xlate.poke(3.U) // VS and G stages
          req.bits.getGpa.poke(getGpa.B)
          req.bits.memidx.idx.poke(port.U)
        }
        def respond(vpn: Int): Unit = {
          val reply = io.ptw.resp
          reply.bits.s2xlate.poke(3.U)
          reply.bits.s1.entry.tag.poke((vpn >> 3).U)
          reply.bits.s1.addr_low.poke((vpn & 7).U)
          reply.bits.s1.entry.level.get.poke(0.U)
          reply.bits.s2.entry.level.get.poke(0.U)
          reply.valid.poke(true.B)
          dut.clock.step()
          reply.valid.poke(false.B)
        }

        // One distinct page per port. Hold all misses outstanding, then return them in reverse issue order.
        val pages = Seq(0, matrix, stream, evu, store, prefetch, prefetch + 1).map(i => i -> (0x100 + i * 8))
        for ((port, vpn) <- pages) {
          request(port, vpn, getGpa = port == store || port == evu)
        }
        dut.clock.step()
        io.tlb.req.foreach(_.valid.poke(false.B))
        val issued = (0 until pages.size).map { _ =>
          io.ptw.req.head.valid.expect(true.B)
          val vpn = io.ptw.req.head.bits.vpn.peek().litValue.toInt
          dut.clock.step()
          vpn
        }
        issued.sorted shouldBe pages.map(_._2).sorted
        io.ptw.req.head.valid.expect(false.B)

        for (vpn <- issued.reverse) {
          val port = pages.find(_._2 == vpn).get._1
          val owner = if (port < store) 0 else if (port < prefetch) store else prefetch
          respond(vpn)
          io.tlb.resp.valid.expect(true.B)
          for (i <- 0 until width) {
            io.tlb.resp.bits.vector(i).expect((i == owner).B)
            io.tlb.resp.bits.getGpa(i).expect((i == owner && (port == store || port == evu)).B)
          }
          dut.clock.step()
          io.hint.get.resp.valid.expect((port < evu).B)
        }

        // The first walk for a shared page satisfies both filters. A second reply must not wake either again.
        val sharedVpn = 0x200
        request(matrix, sharedVpn, getGpa = false)
        request(evu, sharedVpn, getGpa = true)
        dut.clock.step()
        io.tlb.req.foreach(_.valid.poke(false.B))
        io.ptw.req.head.valid.expect(true.B)
        io.ptw.req.head.bits.vpn.expect(sharedVpn.U)
        dut.clock.step()
        val secondWalk = io.ptw.req.head.valid.peek().litToBoolean
        if (secondWalk) {
          io.ptw.req.head.bits.vpn.expect(sharedVpn.U)
          dut.clock.step()
        }
        respond(sharedVpn)
        io.tlb.resp.valid.expect(true.B)
        for (i <- 0 until width) {
          io.tlb.resp.bits.vector(i).expect((i == 0).B)
          io.tlb.resp.bits.getGpa(i).expect((i == 0).B)
        }
        io.tlb.resp.bits.data.memidx.idx.expect(matrix.U)
        if (secondWalk) respond(sharedVpn) else dut.clock.step()
        io.hint.get.resp.valid.expect(true.B)
        io.tlb.resp.valid.expect(false.B)
        dut.clock.step()
        io.hint.get.resp.valid.expect(false.B)
      }
  }
}
