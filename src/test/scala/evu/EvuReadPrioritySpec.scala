package evu

import chisel3._
import chiseltest._
import chiseltest.simulator.TreadleBackendAnnotation
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.evu.adapter.EvuVectorParameters
import xiangshan.evu.backend.{AraRegisterFile, OldestRRArbiter, RegisterFile, RegisterReadCollector}
import xiangshan.evu.common.VectorParams

class EvuReadPrioritySpec extends AnyFlatSpec with ChiselScalatestTester {
  private def parameters: Parameters = EvuVectorParameters(Parameters.empty.alterPartial {
    case freechips.rocketchip.tile.XLen => 64
    case freechips.rocketchip.tile.MaxHartIdBits => 1
    case freechips.rocketchip.rocket.PgLevels => 3
  }, 512, 256, 128, VectorParams.lgvParams.copy(diagnosticCounters = true))

  behavior of "EVU demand-first VRF reads"

  it should "count concurrent shared-row prefetches on every edge and clear in-flight counts on reset" in {
    implicit val p: Parameters = parameters
    val ports = for (group <- 0 until 3; port <- 0 until 5) yield (group, port)
    test(new RegisterFile(Seq(5, 5, 5), Seq(1), 1, 1, 4, "vrf_prefetch_count", prefetchPorts = ports))
      .withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        dut.io.pipe_write_reqs(0).request.poke(false.B)
        dut.io.pipe_write_reqs(0).fire.poke(false.B)
        dut.io.pipe_writes(0).valid.poke(false.B)
        dut.io.ll_writes(0).valid.poke(false.B)
        dut.io.mask_read(0)(0).req.valid.poke(false.B)
        for (((group, port), i) <- ports.zipWithIndex) {
          dut.io.read(group)(port).req.valid.poke(false.B)
          val hint = dut.io.prefetch(i)
          hint.bits.eg.poke(port.U)
          hint.bits.oldest.poke(false.B)
          hint.bits.lastOperand.poke(false.B)
          hint.valid.poke((port < 4).B)
        }
        // Three groups share each row: count all 12 collectors on four bank accesses.
        dut.clock.step()
        dut.io.perf.prefetches.expect(12.U)
        for (((_, port), i) <- ports.zipWithIndex) dut.io.prefetch(i).valid.poke((port == 4).B)
        dut.clock.step()
        dut.io.perf.prefetches.expect(15.U)
        dut.io.prefetch.foreach(_.valid.poke(false.B))
        dut.clock.step()
        dut.io.perf.prefetches.expect(15.U)
        dut.reset.poke(true.B)
        dut.clock.step()
        dut.reset.poke(false.B)
        for (_ <- 0 until 3) {
          dut.io.perf.prefetches.expect(0.U)
          dut.clock.step()
        }
      }
  }

  it should "favor a last operand without starving an ordinary demand" in {
    implicit val p: Parameters = parameters
    test(new OldestRRArbiter(2)).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.out.ready.poke(true.B)
      for (i <- 0 until 2) {
        dut.io.in(i).valid.poke(true.B)
        dut.io.in(i).bits.eg.poke(i.U)
        dut.io.in(i).bits.oldest.poke(false.B)
        dut.io.in(i).bits.lastOperand.poke((i == 0).B)
        dut.io.speculative(i).poke(false.B)
      }
      dut.io.chosen.expect(0.U)
      var ordinaryGrants = 0
      var gap = 0
      for (_ <- 0 until 40) {
        if (dut.io.in(1).ready.peek().litToBoolean) {
          ordinaryGrants += 1
          gap = 0
        } else gap += 1
        assert(gap <= 10, "last-operand preference starved an ordinary demand")
        dut.clock.step()
      }
      assert(ordinaryGrants >= 3)
      // SRAM write blockage gives no read opportunities and must not consume
      // the demand's fairness budget or falsely acknowledge either request.
      dut.io.out.ready.poke(false.B)
      dut.clock.step(5)
      dut.io.in.foreach(_.ready.expect(false.B))
    }
  }

  it should "clear a same-row follower's age and advance RR from the primary grant" in {
    implicit val p: Parameters = parameters
    test(new OldestRRArbiter(3, shareRow = true)).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.out.ready.poke(true.B)
      for (i <- 0 until 3) {
        dut.io.in(i).valid.poke((i != 2).B)
        dut.io.in(i).bits.eg.poke((if (i == 0) 0 else 1).U)
        dut.io.in(i).bits.oldest.poke((i != 1).B)
        dut.io.in(i).bits.lastOperand.poke((i == 2).B)
        dut.io.speculative(i).poke(false.B)
      }
      for (_ <- 0 until 7) {
        dut.io.chosen.expect(0.U)
        dut.io.in(1).ready.expect(false.B)
        dut.clock.step()
      }
      // Port 1 is close to saturation; port 2 now wins and serves its row.
      dut.io.in(2).valid.poke(true.B)
      dut.io.chosen.expect(2.U)
      dut.io.in(1).ready.expect(true.B)
      dut.clock.step()
      dut.io.in(0).bits.oldest.poke(false.B)
      dut.io.in(2).bits.oldest.poke(false.B)
      dut.io.in(2).bits.lastOperand.poke(false.B)
      dut.io.chosen.expect(0.U) // all ranks equal: after primary 2, RR starts at 0
      dut.io.in(2).valid.poke(false.B)
      dut.io.in(0).bits.oldest.poke(true.B)
      for (_ <- 0 until 7) {
        dut.io.chosen.expect(0.U) // follower did not retain its old age
        dut.clock.step()
      }
      assert((0 until 4).exists { _ =>
        val served = dut.io.in(1).ready.peek().litToBoolean
        dut.clock.step()
        served
      }, "the ordinary demand must progress after aging again")
    }
  }

  it should "attribute direct, buffered and discarded prefetches and demand wait to the right port" in {
    implicit val p: Parameters = parameters
    test(new RegisterFile(Seq(1), Seq(1), 1, 1, 4, "vrf_port_events", prefetchPorts = Seq((0, 0))))
      .withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        val read = dut.io.read(0)(0).req
        val mask = dut.io.mask_read(0)(0).req
        val hint = dut.io.prefetch(0)
        for (r <- Seq(read, mask)) {
          r.valid.poke(false.B)
          r.bits.eg.poke(3.U)
          r.bits.oldest.poke(false.B)
          r.bits.lastOperand.poke(false.B)
        }
        dut.io.pipe_write_reqs(0).request.poke(false.B)
        dut.io.pipe_write_reqs(0).fire.poke(false.B)
        dut.io.pipe_writes(0).valid.poke(false.B)
        dut.io.ll_writes(0).valid.poke(false.B)
        hint.bits.eg.poke(3.U)
        hint.bits.oldest.poke(false.B)
        hint.bits.lastOperand.poke(false.B)
        def issueHint(): Unit = {
          hint.valid.poke(true.B)
          dut.clock.step()
          hint.valid.poke(false.B)
        }
        def consume(): Unit = {
          read.valid.poke(true.B)
          read.ready.expect(true.B)
          dut.clock.step()
          read.valid.poke(false.B)
        }
        issueHint()
        consume() // consume at SRAM return
        issueHint()
        dut.clock.step(2)
        consume() // consume from the buffer
        issueHint()
        read.bits.eg.poke(4.U)
        read.valid.poke(true.B)
        read.ready.expect(false.B) // replace wrong hint with a demand read
        dut.clock.step()
        consume()
        mask.valid.poke(true.B)
        mask.ready.expect(false.B)
        dut.clock.step()
        mask.ready.expect(true.B)
        dut.clock.step()
        for ((c, hinted) <- dut.io.portCounters.get.zip(Seq(1, 0))) {
          c.returnUsed.expect(hinted.U)
          c.bufferedUsed.expect(hinted.U)
          c.discarded.expect(hinted.U)
          c.demandWait.expect(1.U)
        }
      }
  }

  it should "serve a demand before an oldest prefetch and retain round-robin demand fairness" in {
    implicit val p: Parameters = parameters
    test(new OldestRRArbiter(3)).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      for (i <- 0 until 3) {
        dut.io.in(i).valid.poke(true.B)
        dut.io.in(i).bits.eg.poke(i.U)
        dut.io.in(i).bits.oldest.poke((i == 0).B)
        dut.io.in(i).bits.lastOperand.poke(false.B)
        dut.io.speculative(i).poke((i == 0).B)
      }
      dut.io.out.ready.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.in.foreach(_.ready.expect(false.B))
      dut.clock.step(3)
      dut.io.out.ready.poke(true.B)
      var previous = -1
      for (_ <- 0 until 8) {
        val winner = dut.io.chosen.peek().litValue.toInt
        assert(winner == 1 || winner == 2)
        assert(winner != previous)
        previous = winner
        dut.io.in(0).ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.in(1).valid.poke(false.B)
      dut.io.in(2).valid.poke(false.B)
      dut.io.chosen.expect(0.U)
      dut.io.in(0).ready.expect(true.B)
    }
  }

  it should "collect the current demand before a hint and reuse the successor response" in {
    implicit val p: Parameters = parameters
    test(new RegisterReadCollector).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.bypass.poke(false.B)
      dut.io.client.req.valid.poke(true.B)
      dut.io.client.req.bits.eg.poke(3.U)
      dut.io.client.req.bits.oldest.poke(false.B)
      dut.io.client.req.bits.lastOperand.poke(false.B)
      dut.io.prefetch.valid.poke(true.B)
      dut.io.prefetch.bits.eg.poke(4.U)
      dut.io.prefetch.bits.oldest.poke(true.B)
      dut.io.prefetch.bits.lastOperand.poke(false.B)
      dut.io.memory.req.ready.poke(true.B)
      dut.io.memory.resp.valid.poke(false.B)
      dut.io.memory.resp.bits.poke(0.U)
      dut.io.memory.req.bits.eg.expect(3.U)
      dut.io.memory.speculative.expect(false.B)
      dut.io.prefetched.expect(false.B)
      dut.clock.step()
      dut.io.memory.resp.valid.poke(true.B)
      dut.io.memory.resp.bits.poke(0x123.U)
      dut.io.client.req.ready.expect(true.B)
      dut.io.client.resp.expect(0x123.U)
      dut.io.memory.req.bits.eg.expect(4.U)
      dut.io.memory.speculative.expect(true.B)
      dut.io.prefetched.expect(true.B)
      dut.clock.step()
      dut.io.prefetch.valid.poke(false.B)
      dut.io.client.req.bits.eg.poke(4.U)
      dut.io.memory.resp.bits.poke(0x456.U)
      dut.io.client.req.ready.expect(true.B)
      dut.io.client.resp.expect(0x456.U)
      dut.io.prefetchUsed.expect(true.B)
      dut.io.memory.req.valid.expect(false.B)
      dut.clock.step()
      dut.io.client.req.valid.poke(false.B)
      dut.io.memory.resp.valid.poke(false.B)
      dut.io.prefetchUsed.expect(false.B)
    }
  }

  it should "count an outstanding wrong hint and replace it when its response arrives" in {
    implicit val p: Parameters = parameters
    test(new RegisterReadCollector).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.bypass.poke(false.B)
      dut.io.client.req.valid.poke(false.B)
      dut.io.client.req.bits.eg.poke(3.U)
      dut.io.client.req.bits.oldest.poke(false.B)
      dut.io.client.req.bits.lastOperand.poke(false.B)
      dut.io.prefetch.valid.poke(true.B)
      dut.io.prefetch.bits.eg.poke(4.U)
      dut.io.prefetch.bits.oldest.poke(false.B)
      dut.io.prefetch.bits.lastOperand.poke(false.B)
      dut.io.memory.req.ready.poke(true.B)
      dut.io.memory.resp.valid.poke(false.B)
      dut.io.memory.resp.bits.poke(0.U)
      dut.clock.step()
      dut.io.prefetch.valid.poke(false.B)
      dut.io.client.req.valid.poke(true.B)
      dut.io.demandPrefetchWait.expect(true.B)
      dut.io.memory.req.valid.expect(false.B)
      dut.clock.step()
      dut.io.memory.resp.valid.poke(true.B)
      dut.io.memory.resp.bits.poke(0xbad.U)
      dut.io.prefetchDiscarded.expect(true.B)
      dut.io.client.req.ready.expect(false.B)
      dut.io.memory.req.valid.expect(true.B)
      dut.io.memory.req.bits.eg.expect(3.U)
      dut.io.memory.speculative.expect(false.B)
      dut.clock.step()
      dut.io.memory.resp.bits.poke(0x789.U)
      dut.io.client.req.ready.expect(true.B)
      dut.io.client.resp.expect(0x789.U)
      dut.io.prefetchUsed.expect(false.B)
      dut.reset.poke(true.B)
      dut.io.client.req.ready.expect(false.B)
      dut.clock.step()
      dut.reset.poke(false.B)
      dut.io.memory.resp.valid.poke(false.B)
      dut.io.client.req.ready.expect(false.B)
    }
  }

  it should "preserve demand priority through both levels and equal-row sharing" in {
    implicit val p: Parameters = parameters
    test(new AraRegisterFile(Seq(2, 1), Seq(1), 1, 1, 4, "vrf_demand_priority"))
      .withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        val ports = Seq(dut.io.read(0)(0), dut.io.read(0)(1), dut.io.read(1)(0), dut.io.mask_read(0)(0))
        ports.foreach { port =>
          port.req.valid.poke(false.B)
          port.req.bits.eg.poke(0.U)
          port.req.bits.oldest.poke(false.B)
          port.req.bits.lastOperand.poke(false.B)
          port.speculative.poke(false.B)
        }
        dut.io.pipe_write_reqs(0).request.poke(false.B)
        dut.io.pipe_write_reqs(0).fire.poke(false.B)
        dut.io.pipe_write_reqs(0).bank_sel.poke(0.U)
        dut.io.pipe_write_reqs(0).pipe_depth.poke(0.U)
        dut.io.pipe_write_reqs(0).oldest.poke(false.B)
        dut.io.ll_writes(0).valid.poke(false.B)
        val write = dut.io.pipe_writes(0)
        write.bits.mask.poke(((BigInt(1) << 256) - 1).U)
        for ((eg, value) <- Seq(3 -> 0x123, 19 -> 0x456)) {
          write.valid.poke(true.B)
          write.bits.eg.poke(eg.U)
          write.bits.data.poke(value.U)
          dut.clock.step()
        }
        write.valid.poke(false.B)
        ports(0).req.valid.poke(true.B)
        ports(0).req.bits.eg.poke(3.U)
        ports(0).req.bits.oldest.poke(true.B)
        ports(0).req.bits.lastOperand.poke(false.B)
        ports(0).speculative.poke(true.B)
        ports(1).req.valid.poke(true.B)
        ports(1).req.bits.eg.poke(19.U)
        ports(0).req.ready.expect(false.B)
        ports(1).req.ready.expect(true.B)
        dut.clock.step()
        ports(1).req.valid.poke(false.B)
        ports(1).resp.valid.expect(true.B)
        ports(1).resp.bits.expect(0x456.U)

        // The equal-row demand must carry its priority past an older hint.
        ports(2).req.valid.poke(true.B)
        ports(2).req.bits.eg.poke(3.U)
        ports(3).req.valid.poke(true.B)
        ports(3).req.bits.eg.poke(19.U)
        ports(3).req.bits.oldest.poke(true.B)
        ports(3).req.bits.lastOperand.poke(false.B)
        ports(3).speculative.poke(true.B)
        ports(0).req.ready.expect(true.B)
        ports(2).req.ready.expect(true.B)
        ports(3).req.ready.expect(false.B)
        dut.io.prefetchDeferred.expect(true.B)
        dut.io.demandPrefetchBlocked.expect(false.B)
        dut.clock.step()
        ports.foreach(_.req.valid.poke(false.B))
        for (i <- Seq(0, 2)) {
          ports(i).resp.valid.expect(true.B)
          ports(i).resp.bits.expect(0x123.U)
        }
        ports(3).resp.valid.expect(false.B)
      }
  }
}
