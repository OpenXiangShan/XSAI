package xiangshan.evucheck

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.TreadleBackendAnnotation
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import top.ArgParser
import xiangshan.{ExternalVectorKey, XSCoreParamsKey, XSTileKey}
import xiangshan.backend.BackendParams
import xiangshan.backend.fu.matrix.Bundles.AmuCtrlIO
import xiangshan.backend.rob.AmuCtrlBuffer
import xiangshan.evu.{EvuStatus, EvuCoreCommand, EvuDispatchRequest, EvuCommandOutcome, EvuIsa, EvuPageMap}

class EvuAmuCompletionHarness(mreleaseMode: Boolean = false)(implicit p: Parameters) extends Module {
  private implicit val backend: BackendParams = p(XSCoreParamsKey).backendParams
  backend.allSchdParams.foreach(_.bindBackendParam(backend))
  backend.allIssueParams.foreach(_.bindBackendParam(backend))
  backend.allExuParams.foreach(_.bindBackendParam(backend))
  private val ep = p(ExternalVectorKey)
  val io = IO(new Bundle {
    val index = Input(UInt(5.W))
    val enqueue = Input(Bool())
    val writeback = Input(Bool())
    val commit = Input(Bool())
    val commitNext = Input(Bool())
    val publication = Flipped(Valid(UInt(6.W)))
    val retiredTag = Output(UInt(6.W))
    val unresolved = Output(Bool())
    val needAmu = Input(Bool())
    val pc = Input(UInt(64.W))
    val instr = Input(UInt(32.W))
    val base = Input(UInt(64.W))
    val pageMap = Input(new EvuPageMap(ep))
    val matrix = Input(Bool())
    val matrixData = Input(UInt(AmuCtrlIO.dataWidth.W))
    val issueReady = Input(Bool())
    val issued = Output(Valid(new Bundle {
      val pc = UInt(64.W)
      val instr = UInt(32.W)
      val pageMap = new EvuPageMap(ep)
      val matrix = Bool()
      val op = UInt(2.W)
      val matrixData = UInt(AmuCtrlIO.dataWidth.W)
    }))
    val releaseDrainAccepted = Output(Bool())
    val completion = Flipped(Decoupled(new EvuCommandOutcome))
    val status = Output(Valid(new EvuStatus))
    val redirect = Input(Bool())
    val busy = Output(Bool())
    val committedBusy = Output(Bool())
    val preflightBusy = Output(Bool())
  })
  val amu = Module(new AmuCtrlBuffer)
  amu.io.dispatchDemand.foreach(_ := false.B)
  amu.io.dispatchEvuMaps.foreach(_ := 0.U) // This harness drives ROB enqueue directly.
  amu.io.configPublished := io.publication
  val releaseDrain = amu.io.evuMreleaseDrainRequest.get
  releaseDrain.ready := true.B
  io.releaseDrainAccepted := releaseDrain.fire
  val releaseDrainDone = RegNext(releaseDrain.fire, false.B)
  val releaseDrainOwner = RegEnable(releaseDrain.bits, releaseDrain.fire)
  amu.io.evuMreleaseDrainDone.get.valid := releaseDrainDone
  amu.io.evuMreleaseDrainDone.get.bits := releaseDrainOwner
  io.retiredTag := amu.io.evuRetired.bits.robTag
  io.unresolved := amu.io.evuPreflightReasons.unpublishedControl
  amu.io.enq := 0.U.asTypeOf(amu.io.enq)
  amu.io.enq(0).valid := io.enqueue
  amu.io.enq(0).reqValid := io.enqueue
  amu.io.enq(0).allocPtr.value := io.index
  amu.io.enq(0).needAMU := io.needAmu
  amu.io.enq(0).evuMemory := !io.matrix && (xiangshan.evu.EvuIsa.isLoad(io.instr(31, 25)) ||
    xiangshan.evu.EvuIsa.isStore(io.instr(31, 25)))
  amu.io.wb := 0.U.asTypeOf(amu.io.wb)
  val command = WireDefault(0.U.asTypeOf(new EvuCoreCommand(ep)))
  command.pc := io.pc
  command.instr := io.instr
  command.base := io.base
  command.length := ep.vlenBytes.U
  command.vl := EvuIsa.cpuCommandVl(ep, io.instr, command.config.vl)
  command.pageMap := io.pageMap
  val wb = amu.io.wb.find(_.bits.amuCtrl.nonEmpty).get
  wb.valid := io.writeback
  wb.bits.amuCtrl.get.valid := true.B
  wb.bits.robIdx.value := io.index
  wb.bits.amuCtrl.get.bits.op := Mux(io.matrix,
    (if (mreleaseMode) AmuCtrlIO.releaseOp() else AmuCtrlIO.mmaOp()), AmuCtrlIO.arithOp())
  wb.bits.amuCtrl.get.bits.evu := !io.matrix
  wb.bits.amuCtrl.get.bits.data := Mux(io.matrix, io.matrixData, command.asUInt)
  amu.io.deqCommit := 0.U.asTypeOf(amu.io.deqCommit)
  amu.io.deqCommit(0).valid := io.commit
  amu.io.deqCommit(0).ptr.value := io.index
  amu.io.deqCommit(1).valid := io.commitNext
  amu.io.deqCommit(1).ptr.value := io.index + 1.U
  amu.io.redirect := 0.U.asTypeOf(amu.io.redirect)
  amu.io.redirect.valid := io.redirect
  amu.io.redirect.all := io.redirect
  amu.io.hartId.foreach(_ := 0.U)
  // Match the core's single, oldest-first AMU dispatch handshake.
  val issue = amu.io.toAMU
  issue.ready := io.issueReady
  val issued = issue.bits.data.asTypeOf(new EvuDispatchRequest(ep))
  require(io.completion.bits.getWidth == 77 && issue.bits.data.getWidth == issued.getWidth)
  io.issued.valid := issue.fire
  io.issued.bits.pc := issued.pc
  io.issued.bits.instr := issued.instr
  io.issued.bits.pageMap.enabled := issued.pageMap.enabled
  io.issued.bits.pageMap.base := issued.base
  io.issued.bits.pageMap.length := issued.pageMap.length
  io.issued.bits.pageMap.ppn := issued.pageMap.ppn
  io.issued.bits.matrix := !issue.bits.evu
  io.issued.bits.op := issue.bits.op
  io.issued.bits.matrixData := issue.bits.data
  amu.io.evuCompletion.get <> io.completion
  io.status := amu.io.evuStatus.get
  io.busy := amu.io.evuBusy
  io.committedBusy := amu.io.evuCommittedBusy
  io.preflightBusy := amu.io.evuPreflightBusy
}

class EvuAmuCompletionSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "AMU ordered EVU completions"

  it should "publish the configuration rather than older arithmetic retiring in the same cycle" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { d =>
      val i = d.io
      i.issueReady.poke(false.B); i.commit.poke(false.B); i.commitNext.poke(false.B)
      i.publication.valid.poke(false.B); i.redirect.poke(false.B); i.completion.valid.poke(false.B)
      i.matrix.poke(false.B); i.needAmu.poke(true.B)
      for ((op, n) <- Seq(0x32, 0x45).zipWithIndex) {
        i.index.poke(n.U); i.instr.poke(((BigInt(op) << 25) | 0x0b).U)
        i.enqueue.poke(true.B); d.clock.step(); i.enqueue.poke(false.B)
        i.writeback.poke(true.B); d.clock.step(); i.writeback.poke(false.B)
      }
      i.index.poke(0.U); i.commit.poke(true.B); i.commitNext.poke(true.B)
      i.retiredTag.expect(1.U); d.clock.step(); i.commit.poke(false.B); i.commitNext.poke(false.B)
      i.preflightBusy.expect(true.B); i.unresolved.expect(true.B)
      i.publication.valid.poke(true.B); i.publication.bits.poke(33.U); d.clock.step()
      i.unresolved.expect(true.B)
      i.publication.bits.poke(1.U); d.clock.step(); i.publication.valid.poke(false.B)
      i.unresolved.expect(false.B); i.preflightBusy.expect(true.B)
      // A second SETVLI with the same payload must not inherit the first publication.
      i.index.poke(2.U); i.enqueue.poke(true.B); d.clock.step(); i.enqueue.poke(false.B)
      i.writeback.poke(true.B); d.clock.step(); i.writeback.poke(false.B)
      i.unresolved.expect(true.B); i.commit.poke(true.B); d.clock.step(); i.commit.poke(false.B)
      i.publication.valid.poke(true.B); i.publication.bits.poke(1.U); d.clock.step()
      i.unresolved.expect(true.B)
      i.publication.bits.poke(2.U); d.clock.step(); i.publication.valid.poke(false.B)
      i.unresolved.expect(true.B) // Both controls are still live, not just the new owner.
    }
  }

  it should "restore separate page maps while preserving arithmetic and CUTE payloads" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      def clear(x: Data): Unit = x match {
        case b: Bool => b.poke(false.B)
        case u: UInt => u.poke(0.U)
        case v: Vec[_] => v.foreach(clear)
        case b: Bundle => b.elements.values.foreach(clear)
      }
      dut.io.index.poke(0.U)
      dut.io.enqueue.poke(false.B)
      dut.io.writeback.poke(false.B)
      dut.io.commit.poke(false.B)
      dut.io.needAmu.poke(true.B)
      dut.io.pc.poke(0.U)
      dut.io.instr.poke(0.U)
      dut.io.matrix.poke(false.B)
      dut.io.matrixData.poke(0.U)
      dut.io.issueReady.poke(false.B)
      dut.io.redirect.poke(false.B)
      dut.io.completion.valid.poke(false.B)
      clear(dut.io.completion.bits)
      clear(dut.io.pageMap)
      val functions = Seq(0x10, 0x30, 0x11)
      for ((function, index) <- functions.zipWithIndex) {
        dut.io.index.poke(index.U)
        dut.io.pc.poke((0x80004000L + index * 4).U)
        dut.io.instr.poke(((BigInt(function) << 25) | 0xb).U)
        dut.io.enqueue.poke(true.B)
        dut.clock.step()
        dut.io.enqueue.poke(false.B)
        dut.io.pageMap.enabled.poke(true.B)
        dut.io.base.poke((0x10000 + index * 4096).U)
        dut.io.pageMap.base.poke((0x10000 + index * 4096).U)
        dut.io.pageMap.length.poke((64 + index).U)
        dut.io.pageMap.ppn.zipWithIndex.foreach { case (ppn, page) => ppn.poke((100 + index * 3 + page).U) }
        dut.io.writeback.poke(true.B)
        dut.clock.step()
        dut.io.writeback.poke(false.B)
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
      }
      dut.io.issueReady.poke(true.B)
      for (index <- 0 until 3) {
        dut.io.issued.valid.expect(true.B)
        dut.io.issued.bits.pc.expect((0x80004000L + index * 4).U)
        dut.io.issued.bits.instr.expect(((BigInt(functions(index)) << 25) | 0xb).U)
        dut.io.issued.bits.matrix.expect(false.B)
        if (index == 1) dut.io.issued.bits.pageMap.enabled.expect(false.B)
        else {
          dut.io.issued.bits.pageMap.enabled.expect(true.B)
          dut.io.issued.bits.pageMap.base.expect((0x10000 + index * 4096).U)
          dut.io.issued.bits.pageMap.ppn.zipWithIndex.foreach { case (ppn, page) => ppn.expect((100 + index * 3 + page).U) }
        }
        dut.clock.step()
      }
      dut.io.matrix.poke(true.B)
      val highBit = BigInt(1) << (dut.io.matrixData.getWidth - 1)
      for ((data, index) <- Seq(highBit | BigInt("123456789abcdef", 16), BigInt(0)).zipWithIndex) {
        dut.io.issueReady.poke(false.B)
        dut.io.index.poke((3 + index).U)
        dut.io.matrixData.poke(data.U)
        dut.io.enqueue.poke(true.B)
        dut.clock.step()
        dut.io.enqueue.poke(false.B)
        dut.io.writeback.poke(true.B)
        dut.clock.step()
        dut.io.writeback.poke(false.B)
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
        dut.io.issueReady.poke(true.B)
        dut.io.issued.valid.expect(true.B)
        dut.io.issued.bits.matrix.expect(true.B)
        dut.io.issued.bits.matrixData.expect(data.U)
        dut.clock.step()
        dut.io.issued.valid.expect(false.B)
      }
    }
  }

  it should "drain retired memory before traps without waiting for a faulting uncommitted instruction" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.index.poke(0.U)
      dut.io.enqueue.poke(false.B)
      dut.io.writeback.poke(false.B)
      dut.io.commit.poke(false.B)
      dut.io.needAmu.poke(true.B)
      dut.io.pc.poke(0x80004000L.U)
      dut.io.instr.poke(((BigInt(0x53) << 25) | 0xb).U)
      dut.io.issueReady.poke(false.B)
      dut.io.redirect.poke(false.B)
      dut.io.completion.valid.poke(false.B)
      def clear(x: Data): Unit = x match {
        case b: Bool => b.poke(false.B)
        case u: UInt => u.poke(0.U)
        case v: Vec[_] => v.foreach(clear)
        case b: Bundle => b.elements.values.foreach(clear)
      }
      clear(dut.io.completion.bits)
      def writeback(index: Int): Unit = {
        dut.io.index.poke(index.U)
        dut.io.enqueue.poke(true.B)
        dut.clock.step()
        dut.io.enqueue.poke(false.B)
        dut.io.writeback.poke(true.B)
        dut.clock.step()
        dut.io.writeback.poke(false.B)
      }
      writeback(0)
      dut.io.busy.expect(true.B)
      dut.io.committedBusy.expect(false.B)
      dut.io.commit.poke(true.B)
      dut.clock.step()
      dut.io.commit.poke(false.B)
      dut.io.committedBusy.expect(true.B) // Retired but not yet accepted also counts.
      dut.io.issueReady.poke(true.B)
      dut.io.issued.valid.expect(true.B)
      dut.clock.step()
      writeback(1) // A later preflight fault never commits or reaches the EVU.
      dut.io.issued.valid.expect(false.B)
      dut.io.committedBusy.expect(true.B)
      dut.io.completion.valid.poke(true.B)
      dut.io.completion.ready.expect(true.B)
      dut.clock.step()
      dut.io.completion.valid.poke(false.B)
      dut.io.committedBusy.expect(true.B) // Include the CSR status propagation.
      dut.clock.step(5)
      dut.io.committedBusy.expect(false.B)
      dut.io.busy.expect(true.B) // The fault itself must not keep the trap blocked.
      dut.io.issued.valid.expect(false.B)
    }
  }

  it should "resume after retirement has passed scalar entries with coupled issue" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case ExternalVectorKey => base(ExternalVectorKey).copy(decoupledAmuIssue = false)
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.index.poke(0.U)
      dut.io.enqueue.poke(false.B)
      dut.io.writeback.poke(false.B)
      dut.io.commit.poke(false.B)
      dut.io.needAmu.poke(true.B)
      dut.io.pc.poke(0.U)
      dut.io.instr.poke(0.U)
      dut.io.issueReady.poke(true.B)
      dut.io.redirect.poke(false.B)
      dut.io.completion.valid.poke(false.B)
      def clear(x: Data): Unit = x match {
        case b: Bool => b.poke(false.B)
        case u: UInt => u.poke(0.U)
        case v: Vec[_] => v.foreach(clear)
        case b: Bundle => b.elements.values.foreach(clear)
      }
      clear(dut.io.completion.bits)
      def prepare(index: Int, needAmu: Boolean, instr: BigInt): Unit = {
        dut.io.index.poke(index.U)
        dut.io.pc.poke((0x80003000L + index * 4).U)
        dut.io.instr.poke(instr.U)
        dut.io.needAmu.poke(needAmu.B)
        dut.io.enqueue.poke(true.B)
        dut.clock.step()
        dut.io.enqueue.poke(false.B)
        if (needAmu) {
          dut.io.writeback.poke(true.B)
          dut.clock.step()
          dut.io.writeback.poke(false.B)
        }
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
      }
      prepare(0, true, BigInt("3400000b", 16))
      dut.io.issued.valid.expect(true.B)
      dut.clock.step()
      for (index <- 1 to 12) prepare(index, false, 0)
      prepare(13, true, (BigInt(1) << 25) | 0xb)
      dut.io.issued.valid.expect(false.B)
      dut.io.completion.valid.poke(true.B)
      dut.io.completion.ready.expect(true.B)
      dut.clock.step()
      dut.io.completion.valid.poke(false.B)
      var issued = false
      for (_ <- 0 until 20) {
        if (dut.io.issued.valid.peek().litToBoolean) {
          issued shouldBe false
          dut.io.issued.bits.pc.expect(0x80003034L.U)
          issued = true
        }
        dut.clock.step()
      }
      issued shouldBe true
    }
  }

  it should "issue beyond the retirement window while an old EVU command is unfinished" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.index.poke(0.U)
      dut.io.enqueue.poke(false.B)
      dut.io.writeback.poke(false.B)
      dut.io.commit.poke(false.B)
      dut.io.needAmu.poke(true.B)
      dut.io.pc.poke(0.U)
      dut.io.instr.poke(0.U)
      dut.io.issueReady.poke(false.B)
      dut.io.redirect.poke(false.B)
      dut.io.completion.valid.poke(false.B)
      for (index <- 0 until 20) {
        dut.io.index.poke(index.U)
        dut.io.pc.poke((0x80002000L + index * 4).U)
        dut.io.instr.poke(((BigInt(1) << 25) | 0xb).U)
        dut.io.enqueue.poke(true.B)
        dut.clock.step()
        dut.io.enqueue.poke(false.B)
        dut.io.writeback.poke(true.B)
        dut.clock.step()
        dut.io.writeback.poke(false.B)
        dut.io.commit.poke(true.B)
        dut.clock.step()
        dut.io.commit.poke(false.B)
      }
      dut.io.issueReady.poke(true.B)
      var issued = 0
      for (_ <- 0 until 35) {
        if (dut.io.issued.valid.peek().litToBoolean) {
          dut.io.issued.bits.pc.expect((0x80002000L + issued * 4).U)
          issued += 1
        }
        dut.clock.step()
      }
      issued shouldBe 20
      dut.io.busy.expect(true.B)
      dut.io.completion.ready.expect(true.B)
      dut.io.issued.valid.expect(false.B)
    }
  }

  it should "drain only work older than mrelease and then resume younger EVU issues" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness(mreleaseMode = true))
      .withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        val i = dut.io
        i.index.poke(0.U)
        i.enqueue.poke(false.B)
        i.writeback.poke(false.B)
        i.commit.poke(false.B)
        i.commitNext.poke(false.B)
        i.needAmu.poke(true.B)
        i.pc.poke(0x80004000L.U)
        i.instr.poke(((BigInt(0x32) << 25) | 0x0b).U)
        i.base.poke(0.U)
        i.matrix.poke(false.B)
        i.matrixData.poke(0.U)
        i.issueReady.poke(true.B)
        i.redirect.poke(false.B)
        i.publication.valid.poke(false.B)
        i.completion.valid.poke(false.B)
        def clear(x: Data): Unit = x match {
          case b: Bool => b.poke(false.B)
          case u: UInt => u.poke(0.U)
          case v: Vec[_] => v.foreach(clear)
          case b: Bundle => b.elements.values.foreach(clear)
        }
        clear(i.completion.bits)
        clear(i.pageMap)

        def enqueue(index: Int, matrix: Boolean, instr: BigInt): Unit = {
          i.index.poke(index.U)
          i.matrix.poke(matrix.B)
          i.instr.poke(instr.U)
          i.enqueue.poke(true.B)
          dut.clock.step()
          i.enqueue.poke(false.B)
          i.writeback.poke(true.B)
          dut.clock.step()
          i.writeback.poke(false.B)
          i.commit.poke(true.B)
          dut.clock.step()
          i.commit.poke(false.B)
        }

        enqueue(0, matrix = false, (BigInt(0x32) << 25) | 0x0b)
        i.issued.valid.expect(true.B)
        i.issued.bits.matrix.expect(false.B)
        dut.clock.step()
        enqueue(1, matrix = true, 0)
        enqueue(2, matrix = false, (BigInt(0x32) << 25) | 0x0b)
        i.issued.valid.expect(false.B)
        i.releaseDrainAccepted.expect(false.B)

        val c = i.completion.bits
        c.exception.poke(false.B)
        c.fflags.poke(0.U)
        c.vxsat.poke(false.B)
        c.cause.poke(0.U)
        c.tvalValid.poke(false.B)
        c.tval.poke(0.U)

        i.completion.valid.poke(true.B)
        i.completion.ready.expect(true.B)
        dut.clock.step()
        i.completion.valid.poke(false.B)

        var drainAccepted = false
        var sawRelease = false
        var sawYoungerEvu = false
        for (_ <- 0 until 30) {
          if (i.releaseDrainAccepted.peek().litToBoolean) drainAccepted = true
          if (i.issued.valid.peek().litToBoolean) {
            if (i.issued.bits.matrix.peek().litToBoolean) {
              i.issued.bits.op.expect(AmuCtrlIO.releaseOp())
              drainAccepted shouldBe true
              sawRelease shouldBe false
              sawRelease = true
            } else if (sawRelease) {
              sawYoungerEvu shouldBe false
              sawYoungerEvu = true
            }
          }
          dut.clock.step()
        }
        drainAccepted shouldBe true
        sawRelease shouldBe true
        sawYoungerEvu shouldBe true
      }
  }

  for (lookahead <- Seq(false, true)) {
    it should s"consume arithmetic and configuration completions once with lookahead=$lookahead" in {
      val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
        "--disable-perf", "--disable-alwaysdb"))
      implicit val p: Parameters = base.alterPartial {
        case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
        case ExternalVectorKey => base(ExternalVectorKey).copy(completionLookahead = lookahead)
      }
      test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
        val arithmeticPc = BigInt("80001100", 16)
        val configPc = BigInt("8000113a", 16)
        val arithmeticInstr = BigInt("6855a68b", 16)
        val configInstr = BigInt("8a00000b", 16)
        val faultAddress = BigInt("ffffffff81234008", 16)
        def completion(flags: Int, dirty: Boolean, fault: Boolean = false): Unit = {
          val c = dut.io.completion.bits
          c.tval.poke((if (fault) faultAddress else BigInt(0)).U)
          c.tvalValid.poke(fault.B)
          c.exception.poke(fault.B)
          c.fflags.poke(flags.U)
          c.vxsat.poke(false.B)
          c.dirtyVs.poke((dirty && !fault).B)
          c.cause.poke((if (fault) 6 else 0).U)

        }
        def reset(): Unit = {
          dut.io.index.poke(0.U)
          dut.io.enqueue.poke(false.B)
          dut.io.writeback.poke(false.B)
          dut.io.commit.poke(false.B)
          dut.io.needAmu.poke(true.B)
          dut.io.pc.poke(0.U)
          dut.io.instr.poke(0.U)
          dut.io.issueReady.poke(false.B)
          dut.io.redirect.poke(false.B)
          dut.io.completion.valid.poke(false.B)
          completion(1, dirty = true)
          dut.reset.poke(true.B)
          dut.clock.step(2)
          dut.reset.poke(false.B)
        }
        def prepare(index: Int, pc: BigInt, instr: BigInt, needAmu: Boolean = true): Unit = {
          dut.io.index.poke(index.U)
          dut.io.pc.poke(pc.U)
          dut.io.instr.poke(instr.U)
          dut.io.needAmu.poke(needAmu.B)
          dut.io.enqueue.poke(true.B)
          dut.clock.step()
          dut.io.enqueue.poke(false.B)
          if (needAmu) {
            dut.io.writeback.poke(true.B)
            dut.clock.step()
            dut.io.writeback.poke(false.B)
          }
          dut.io.commit.poke(true.B)
          dut.clock.step()
          dut.io.commit.poke(false.B)
        }
        def expectStatus(pc: BigInt, flags: Int, fault: Boolean = false): Unit = {
          dut.io.status.valid.expect(true.B)
          dut.io.status.bits.pc.expect(pc.U)
          dut.io.status.bits.fflags.expect(flags.U)
          dut.io.status.bits.exception.expect(fault.B)
          dut.io.status.bits.tvalValid.expect(fault.B)
          if (fault) dut.io.status.bits.tval.expect(faultAddress.U)
          dut.io.status.bits.cause.expect((if (fault) 6 else 0).U)
        }
        for ((scalarGap, fault) <- Seq((false, false), (true, false), (false, true))) {
          reset()
          prepare(0, arithmeticPc, arithmeticInstr)
          if (scalarGap) prepare(1, 0, 0, needAmu = false)
          prepare(if (scalarGap) 2 else 1, configPc, configInstr)
          completion(1, dirty = true, fault = fault)
          // An offered completion cannot bypass command acceptance.
          dut.io.completion.valid.poke(true.B)
          dut.io.completion.ready.expect(false.B)
          dut.clock.step(2)
          dut.io.status.valid.expect(false.B)
          dut.io.completion.valid.poke(false.B)
          dut.io.issueReady.poke(true.B)
          for ((pc, instr) <- Seq((arithmeticPc, arithmeticInstr), (configPc, configInstr))) {
            dut.io.issued.valid.expect(true.B)
            dut.io.issued.bits.pc.expect(pc.U)
            dut.io.issued.bits.instr.expect(instr.U)
            dut.clock.step()
          }
          dut.io.issued.valid.expect(false.B)
          dut.io.completion.ready.expect(true.B)
          dut.io.completion.valid.poke(true.B)
          dut.clock.step() // Arithmetic completes before its AMU entry is dequeued.
          expectStatus(arithmeticPc, 1, fault)
          // Keep valid asserted: the configuration completion follows arithmetic.
          completion(0, dirty = true)
          if (!lookahead) {
            dut.io.completion.ready.expect(false.B)
            dut.clock.step()
            dut.io.status.valid.expect(false.B)
          }
          dut.io.completion.ready.expect(true.B)
          dut.clock.step()
          expectStatus(configPc, 0)
          dut.io.completion.valid.poke(false.B)
          dut.io.completion.ready.expect(false.B)
          dut.clock.step()
          for (_ <- 0 until 5) {
            dut.io.status.valid.expect(false.B)
            dut.io.completion.ready.expect(false.B)
            dut.clock.step()
          }
          dut.io.busy.expect(false.B)
        }
        reset()
        prepare(0, arithmeticPc, arithmeticInstr)
        dut.io.busy.expect(true.B)
        dut.io.preflightBusy.expect(false.B)
        dut.io.issueReady.poke(true.B)
        dut.io.issued.valid.expect(true.B)
        dut.clock.step()
        dut.io.completion.valid.poke(true.B)
        dut.io.completion.ready.expect(true.B)
        dut.io.redirect.poke(true.B)
        dut.io.completion.ready.expect(false.B)
        dut.clock.step()
        dut.io.redirect.poke(false.B)
        for (_ <- 0 until 5) {
          dut.io.completion.ready.expect(false.B)
          dut.io.status.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.completion.valid.poke(false.B)
        dut.io.busy.expect(false.B)
        dut.io.preflightBusy.expect(false.B)
        // A completed ordinary instruction still blocks preflight while its
        // status propagates; only control blocks ordinary memory preflight.
        for (f7 <- Seq(1, 0x10, 0x11, 0x45, 0x46)) {
          reset()
          prepare(0, arithmeticPc, (BigInt(f7) << 25) | 0xb)
          dut.io.busy.expect(true.B)
          dut.io.preflightBusy.expect((!Seq(1, 0x10, 0x11).contains(f7)).B)
          dut.io.issueReady.poke(true.B)
          dut.clock.step()
          completion(0, dirty = false)
          dut.io.completion.valid.poke(true.B)
          dut.io.completion.ready.expect(true.B)
          dut.clock.step()
          dut.io.completion.valid.poke(false.B)
          dut.io.preflightBusy.expect(true.B)
          dut.clock.step(3)
          dut.io.preflightBusy.expect(true.B)
          dut.clock.step(2)
          dut.io.preflightBusy.expect(false.B)
          dut.io.busy.expect(false.B)
        }
      }
    }
  }

  it should "accept consecutive completions across scalar gaps, input bubbles and pointer wrap" in {
    val (base, _, _) = ArgParser.parse(Array("--config", "DefaultExternalVectorMatrixConfig",
      "--disable-perf", "--disable-alwaysdb"))
    implicit val p: Parameters = base.alterPartial {
      case XSCoreParamsKey => base(XSTileKey).head.copy(RobSize = 32)
    }
    test(new EvuAmuCompletionHarness).withAnnotations(Seq(TreadleBackendAnnotation)) { dut =>
      dut.io.enqueue.poke(false.B)
      dut.io.writeback.poke(false.B)
      dut.io.commit.poke(false.B)
      dut.io.index.poke(0.U)
      dut.io.needAmu.poke(true.B)
      dut.io.pc.poke(0.U)
      dut.io.instr.poke(0.U)
      dut.io.issueReady.poke(true.B)
      dut.io.redirect.poke(false.B)
      dut.io.completion.valid.poke(false.B)
      def clear(x: Data): Unit = x match {
        case b: Bool => b.poke(false.B)
        case u: UInt => u.poke(0.U)
        case v: Vec[_] => v.foreach(clear)
        case b: Bundle => b.elements.values.foreach(clear)
      }
      clear(dut.io.completion.bits)
      for (round <- 0 until 4) {
        val entries = (round * 20 until (round + 1) * 20)
        val commands = entries.filter(_ % 5 != 2)
        for (number <- entries) {
          val needAmu = commands.contains(number)
          dut.io.index.poke((number % 32).U)
          dut.io.pc.poke((0x80006000L + number * 4).U)
          dut.io.instr.poke(((BigInt(0x32) << 25) | 0xb).U)
          dut.io.needAmu.poke(needAmu.B)
          dut.io.enqueue.poke(true.B)
          dut.clock.step()
          dut.io.enqueue.poke(false.B)
          if (needAmu) {
            dut.io.writeback.poke(true.B)
            dut.clock.step()
            dut.io.writeback.poke(false.B)
          }
          dut.io.commit.poke(true.B)
          dut.clock.step()
          dut.io.commit.poke(false.B)
        }
        dut.clock.step(4)
        dut.io.issued.valid.expect(false.B)
        for ((number, position) <- commands.zipWithIndex) {
          if (position == 7) {
            dut.io.completion.valid.poke(false.B)
            dut.clock.step(3)
            dut.io.status.valid.expect(false.B)
          }
          val c = dut.io.completion.bits
          c.fflags.poke((position % 32).U)
          c.vxsat.poke((position % 2 == 1).B)
          c.exception.poke((position == 9).B)
          c.cause.poke((if (position == 9) 6 else 0).U)
          c.dirtyVs.poke((position != 9).B)
          dut.io.completion.valid.poke(true.B)
          dut.io.completion.ready.expect(true.B)
          dut.clock.step()
          dut.io.status.valid.expect(true.B)
          dut.io.status.bits.pc.expect((0x80006000L + number * 4).U)
          dut.io.status.bits.fflags.expect((position % 32).U)
          dut.io.status.bits.vxsat.expect((position % 2 == 1).B)
          dut.io.status.bits.exception.expect((position == 9).B)
          dut.io.status.bits.cause.expect((if (position == 9) 6 else 0).U)
          dut.io.committedBusy.expect(true.B)
        }
        dut.io.completion.valid.poke(false.B)
        dut.io.completion.ready.expect(false.B)
        dut.clock.step(6)
        dut.io.status.valid.expect(false.B)
        dut.io.busy.expect(false.B)
        dut.io.preflightBusy.expect(false.B)
      }
    }
  }
}
