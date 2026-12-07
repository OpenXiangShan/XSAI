package xiangshan.evu.backend

import chisel3._
import chisel3.util._
import freechips.rocketchip.tile.CoreModule
import org.chipsalliance.cde.config.Parameters
import xiangshan.evu.common._

class VectorForwardResult(implicit p: Parameters) extends freechips.rocketchip.tile.CoreBundle with HasVectorParams {
  val eg = UInt(log2Ceil(egsTotal).W)
  val data = UInt(dLen.W)
  val mask = UInt(dLen.W)
  val vat = UInt(vParams.vatSz.W)
}

class RetainedVectorForwardResult(implicit p: Parameters) extends freechips.rocketchip.tile.CoreBundle with HasVectorParams {
  val eg = UInt(log2Ceil(egsTotal).W)
  val data = UInt(dLen.W)
  val byteMask = UInt(dLenB.W)
  val vat = UInt(vParams.vatSz.W)
}

class VectorForwardWriter(implicit p: Parameters) extends freechips.rocketchip.tile.CoreBundle with HasVectorParams {
  val vat = UInt(vParams.vatSz.W)
  val writes = UInt(egsTotal.W)
}

class VectorForwardOperand(implicit p: Parameters) extends freechips.rocketchip.tile.CoreBundle with HasVectorParams {
  val eligible = Output(Bool())
  val mask = Output(UInt(dLen.W))
  val available = Input(Bool())
}

class VectorForwardRead(implicit p: Parameters) extends PipeHazard(0) {
  val mask = UInt(dLen.W)
}

/** Mask-covered bypass; optional bounded recent results never merge old bytes. */
class VectorResultForwarding(sources: Int, readers: Int, nWriters: Int,
    partial: Boolean = false, retainCycles: Int = 0, invalidationPorts: Int = 0)(implicit p: Parameters)
    extends CoreModule with HasVectorParams {
  require(sources >= 0 && readers > 0 && nWriters >= 0 && retainCycles >= 0 && invalidationPorts >= 0)
  val io = IO(new Bundle {
    val tail = Input(UInt(vParams.vatSz.W))
    val results = Input(Vec(sources, Valid(new VectorForwardResult)))
    val writers = Input(Vec(nWriters, Valid(new VectorForwardWriter)))
    val reads = Input(Vec(readers, Valid(new VectorForwardRead)))
    val accepted = Option.when(retainCycles > 0)(Input(Vec(sources, Bool())))
    val invalidate = Input(Vec(invalidationPorts, Valid(UInt(log2Ceil(egsTotal).W))))
    val out = Output(Vec(readers, Valid(UInt(dLen.W))))
    val newerWriter = Output(Vec(readers, Bool()))
    val youngestWriter = Output(Vec(readers, Valid(UInt(vParams.vatSz.W))))
  })
  val recent = if (retainCycles > 0 && sources > 0) {
    val data = Reg(Vec(sources, new RetainedVectorForwardResult))
    val remaining = RegInit(VecInit.fill(sources)(0.U(log2Ceil(retainCycles + 1).W)))
    val previousTail = RegNext(io.tail, 0.U)
    val wrapped = io.tail < previousTail
    Seq.tabulate(sources) { i =>
      val changed = io.invalidate.map(w => w.valid && w.bits === data(i).eg).foldLeft(false.B)(_ || _)
      val result = Wire(Valid(new VectorForwardResult))
      result.valid := remaining(i) =/= 0.U && !changed && !wrapped
      result.bits.eg := data(i).eg
      result.bits.data := data(i).data
      result.bits.mask := ByteWriteMask.expand(data(i).byteMask)
      result.bits.vat := data(i).vat
      when(remaining(i) =/= 0.U) { remaining(i) := remaining(i) - 1.U }
      when(changed || wrapped) { remaining(i) := 0.U }
      // Capture accepted writes only; a held iterative result is still a live source.
      when(io.results(i).valid && io.accepted.get(i) && io.results(i).bits.mask.orR) {
        data(i).eg := io.results(i).bits.eg
        data(i).data := io.results(i).bits.data
        data(i).byteMask := ByteWriteMask.pack(io.results(i).bits.mask)
        data(i).vat := io.results(i).bits.vat
        assert(io.results(i).bits.mask === ByteWriteMask.expand(ByteWriteMask.pack(io.results(i).bits.mask)),
          "Retained forwarding result requires whole-byte enables")
        remaining(i) := retainCycles.U
      }
      result
    }
  } else Seq.empty
  val results = io.results.toSeq ++ recent

  private def reduceTree[T](leaves: Seq[T])(choose: (T, T) => T): T = {
    if (leaves.size == 1) leaves.head
    else {
      val (left, right) = leaves.splitAt(leaves.size / 2)
      choose(reduceTree(left)(choose), reduceTree(right)(choose))
    }
  }

  // VATs are ordered from the queue tail, with subtraction wrapping at vatSz.
  val resultAges = results.map(_.bits.vat - io.tail)
  val writerAges = io.writers.map(_.bits.vat - io.tail)
  val usableResults = results.map { result =>
    result.valid && (if (partial) result.bits.mask.orR else result.bits.mask.andR)
  }
  for (r <- 0 until readers) {
    val read = io.reads(r)
    val readAge = read.bits.vat - io.tail
    val writers = io.writers.zip(writerAges).map { case (writer, age) =>
      (writer.valid && writer.bits.writes(read.bits.eg) && age < readAge, age)
    }
    val (hasWriter, writerAge) = if (nWriters == 0) (false.B, 0.U(vParams.vatSz.W))
      else reduceTree(writers) { case ((leftValid, leftAge), (rightValid, rightAge)) =>
        (leftValid || rightValid, Mux(rightValid && (!leftValid || rightAge > leftAge), rightAge, leftAge))
      }
    io.youngestWriter(r).valid := hasWriter
    io.youngestWriter(r).bits := writerAge

    if (sources == 0) {
      io.out(r) := 0.U.asTypeOf(io.out(r))
      io.newerWriter(r) := false.B
    } else {
      val matches = results.indices.map { i =>
        usableResults(i) && results(i).bits.eg === read.bits.eg && resultAges(i) < readAge
      }
      val indexWidth = log2Ceil(results.size).max(1)
      val (found, age, index) = reduceTree(results.indices.map(i => (matches(i), resultAges(i), i.U(indexWidth.W)))) {
        case ((leftValid, leftAge, leftIndex), (rightValid, rightAge, rightIndex)) =>
          // Keeping the left candidate on ties preserves the original source priority.
          val takeRight = rightValid && (!leftValid || rightAge > leftAge)
          (leftValid || rightValid, Mux(takeRight, rightAge, leftAge), Mux(takeRight, rightIndex, leftIndex))
      }
      val selected = UIntToOH(index, results.size)
      val covered = if (partial) {
        val resultMask = Mux1H(selected, results.map(_.bits.mask))
        read.bits.mask.orR && (resultMask & read.bits.mask) === read.bits.mask
      } else true.B
      val canForward = found && covered && !(hasWriter && age < writerAge)
      val data = Mux1H(selected, results.map(_.bits.data))
      io.out(r).valid := read.valid && canForward && !reset.asBool
      io.out(r).bits := Mux(canForward, if (partial) data & read.bits.mask else data, 0.U)

      // This diagnostic includes intervening writers for older matching results,
      // even if the youngest matching result can still forward.
      val blocked = matches.indices.map(i => matches(i) && resultAges(i) < writerAge)
      io.newerWriter(r) := read.valid && hasWriter && VecInit(blocked).asUInt.orR
    }
  }
}
