package xiangshan.evu.common

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._

import xiangshan.evu.insns.{HasVectorDecoderSignals}

// Per-instruction bundle in the VLSU
class VectorMemMacroOp(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val debug_id = UInt(debugIdSz.W)
  val vat = UInt(vParams.vatSz.W)
  val conservativeOrdering = Bool()

  val base_offset = UInt(pgIdxBits.W)
  val page        = UInt((paddrBits - pgIdxBits).W)
  val stride      = UInt(pgIdxBits.W)

  val segstart = UInt(3.W)
  val segend = UInt(3.W)
  val vstart = UInt(log2Ceil(maxVLMax).W)
  val vl = UInt((1+log2Ceil(maxVLMax)).W)

  val mop = UInt(2.W)
  val vm = Bool()
  val nf = UInt(3.W)

  val idx_size = UInt(2.W)
  val elem_size = UInt(2.W)
  val whole_reg = Bool()
  val store = Bool()
  val fast_sg = Bool()

  def indexed = !mop.isOneOf(mopUnit, mopStrided)
  def seg_nf = Mux(whole_reg, 0.U, nf)
  def wr_nf = Mux(whole_reg, nf, 0.U)
}

// Bundle between VDQ and Backend
class VectorIssueInst(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams with HasVectorDecoderSignals {
  val conservativeMemoryOrdering = Bool()
  val pc = UInt(vaddrBitsExtended.W)
  val bits = UInt(32.W)
  val vconfig = new VConfig
  val fission_vl = Valid(UInt((1+log2Ceil(maxVLMax)).W))

  val vstart = UInt(log2Ceil(maxVLMax).W)
  val segstart = UInt(3.W)
  val segend   = UInt(3.W)
  val rs1_data = UInt(xLen.W)
  val rs2_data = UInt(xLen.W)
  val page = UInt((paddrBits - pgIdxBits).W)
  val vat = UInt(vParams.vatSz.W)
  val rm = UInt(3.W)
  val emul = UInt(2.W)
  val fast_sg = Bool()
  val debug_id = UInt(debugIdSz.W)
  val mop = UInt(2.W) // stored separately from bits since dispatch may need to set this
  val scalarVrfSource = Bool()

  def opcode = bits(6,0)
  def store = opcode(5)
  def mem_idx_size = bits(13,12)
  def mem_elem_size = Mux(mop(0), vconfig.vtype.vsew, bits(13,12))
  def vm = bits(25)
  def orig_mop = bits(27,26)
  def umop = bits(24,20)
  def nf = bits(31,29)
  def wr = orig_mop === mopUnit && umop === lumopWhole
  def seg_nf = Mux(wr, 0.U, nf)
  def wr_nf = Mux(wr, nf, 0.U)
  def vmu = opcode.isOneOf(opcLoad, opcStore)
  def rs1 = bits(19,15)
  def rs2 = bits(24,20)
  def rd  = bits(11,7)
  def may_write_v0 = rd === 0.U && opcode =/= opcStore
  def funct3 = bits(14,12)
  def imm5 = bits(19,15)
  def imm5_sext = Cat(Fill(59, imm5(4)), imm5)
  def funct6 = bits(31,26)
  def writes_xrf = !vmu && ((funct3 === OPMVV && opmf6 === OPMFunct6.wrxunary0) || (funct3 === OPFVV && opff6 === OPFFunct6.wrfunary0))
  def writes_frf = !vmu && (funct3 === OPFVV)
  def sew = vconfig.vtype.vsew

  def isOpi = funct3.isOneOf(OPIVV, OPIVI, OPIVX)
  def isOpm = funct3.isOneOf(OPMVV, OPMVX)
  def isOpf = funct3.isOneOf(OPFVV, OPFVF)

  def opmf6 = Mux(isOpm, OPMFunct6(funct6), OPMFunct6.illegal)
  def opif6 = Mux(isOpi, OPIFunct6(funct6), OPIFunct6.illegal)
  def opff6 = Mux(isOpf, OPFFunct6(funct6), OPFFunct6.illegal)
}

class BackendIssueInst(implicit p: Parameters) extends VectorIssueInst()(p) {
  def extendsSource2: Bool = isOpm && opmf6 === OPMFunct6.xunary0 && rs1(4, 1) === 3.U
  def registerEmul(wide: Bool, narrow: Bool = false.B): UInt = {
    val base = Mux(vconfig.vtype.vlmul_sign, -vconfig.vtype.vlmul_mag.zext,
      vconfig.vtype.vlmul_mag.zext)
    val exponent = base +& wide.asUInt.zext - narrow.asUInt.zext
    Mux(exponent < 0.S, 0.U, exponent.asUInt)(2, 0)
  }
  val reduction = Bool()      // accumulates into vd[0]
  val scalar_to_vd0 = Bool()  // mv scalar to vd[0]
  val wide_vd = Bool()        // vd reads/writes at 2xSEW
  val wide_vs2 = Bool()       // vs2 reads at 2xSEW
  val writes_mask = Bool()    // writes dest as a mask
  val reads_vs1_mask = Bool() // vs1 read as mask
  val reads_vs2_mask = Bool() // vs2 read as mask
  val rs1_is_rs2 = Bool()
  val nf_log2 = UInt(2.W)

  val renv1 = Bool()
  val renv2 = Bool()
  val renvd = Bool()
  val renvm = Bool()
  val wvd = Bool()
}

class IssueQueueInst(nSeqs: Int)(implicit p: Parameters) extends BackendIssueInst()(p) {
  val seq = UInt(nSeqs.W)
}

class VectorPipeWriteReqIO(maxPipeDepth: Int)(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val request = Output(Bool())
  val available = Input(Bool())
  val fire = Output(Bool())
  val bank_sel = Output(UInt(vParams.vrfBanking.W))
  val pipe_depth = Output(UInt((log2Ceil(maxPipeDepth) max 1).W))
  val oldest = Output(Bool())
}

class VectorWrite(writeBits: Int)(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val eg = UInt(log2Ceil(32 * vLen / writeBits).W)
  def bankId = vrfBank(eg)
  val data = UInt(writeBits.W)
  val mask = UInt(writeBits.W)
}

object ByteWriteMask {
  def pack(mask: UInt): UInt = VecInit(mask.asBools.grouped(8).map(_.reduce(_ && _)).toSeq).asUInt
  def expand(mask: UInt): UInt = FillInterleaved(8, mask)
}

class ByteMaskedVectorWrite(writeBits: Int)(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val eg = UInt(log2Ceil(32 * vLen / writeBits).W)
  val data = UInt(writeBits.W)
  val byteMask = UInt((writeBits / 8).W)
  def mask: UInt = ByteWriteMask.expand(byteMask)
}

/** A buffered write remains a dependency until its physical 1RW bank commits it. */
class VectorWriteHazard(implicit p: Parameters) extends PipeHazard(0) {
  val mask = UInt(dLen.W)
}

class ScalarWrite extends Bundle {
  val data = UInt(64.W)
  val fp = Bool()
  val size = UInt(2.W)
  val rd = UInt(5.W)
}

class VectorReadReq(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val eg = UInt(log2Ceil(egsTotal).W)
  val oldest = Bool()
  val lastOperand = Bool()
}

class VectorReadIO(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val req = Decoupled(new VectorReadReq)
  val resp = Input(UInt(dLen.W))
}

class VectorIndexAccessIO(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val ready = Output(Bool())
  val valid = Input(Bool())
  val vrs = Input(UInt(5.W))
  val eidx = Input(UInt((1+log2Ceil(maxVLMax)).W))
  val eew = Input(UInt(2.W))
  val idx = Output(UInt(64.W))
}

class VectorMaskAccessIO(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val ready = Output(Bool())
  val valid = Input(Bool())
  val eidx = Input(UInt((1+log2Ceil(maxVLMax)).W))
  val mask = Output(Bool())
}

class MaskedByte(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val debug_id = UInt(debugIdSz.W)
  val data = UInt(8.W)
  val mask = Bool()
}

class VectorFPFlags(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val vat = UInt(vParams.vatSz.W)
  val flags = UInt(5.W)
}

class ExecuteMicroOp(nFUs: Int)(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams with HasVectorDecoderSignals {
  val fu_sel = UInt(nFUs.W)
  val eidx = UInt(log2Ceil(maxVLMax).W)
  val vl = UInt((1+log2Ceil(maxVLMax)).W)

  val rvs1_eew = UInt(2.W)
  val rvs2_eew = UInt(2.W)
  val rvd_eew = UInt(2.W)
  val vd_eew  = UInt(2.W)
  val sew     = UInt(2.W)

  val scalar = UInt(64.W)

  val use_scalar_rvs1 = Bool()
  def use_normal_rvs1 = !use_scalar_rvs1

  val use_zero_rvs2 = Bool()
  val use_slide_rvs2 = Bool()
  def use_normal_rvs2 = !use_zero_rvs2 && !use_slide_rvs2

  val slide_data = UInt(dLen.W)
  val use_wmask = Bool()
  val eidx_mask = UInt(dLenB.W)
  val full_tail_mask = UInt(dLen.W)
  val rm       = UInt(3.W)
  val acc       = Bool()
  val acc_merge = Bool()
  val acc_slot  = UInt(2.W)
  val acc_copy  = Bool()
  val acc_fold  = Bool()
  val acc_tree  = Bool()
  val acc_direct = Bool()
  val acc_empty = Bool()
  val acc_fold_id = UInt(log2Ceil(dLenB).W)
  val acc_ew   = Bool()

  val iterative = Bool()
  val pipe_depth = UInt(3.W)

  val wvd_eg   = UInt(log2Ceil(egsTotal).W)

  val funct3 = UInt(3.W)
  def isOpi = funct3.isOneOf(OPIVV, OPIVI, OPIVX)
  def isOpm = funct3.isOneOf(OPMVV, OPMVX)
  def isOpf = funct3.isOneOf(OPFVV, OPFVF)

  def opmf6 = Mux(isOpm, OPMFunct6(funct6), OPMFunct6.illegal)
  def opif6 = Mux(isOpi, OPIFunct6(funct6), OPIFunct6.illegal)
  def opff6 = Mux(isOpf, OPFFunct6(funct6), OPFFunct6.illegal)

  def vd_eew8  = vd_eew === 0.U
  def vd_eew16 = vd_eew === 1.U
  def vd_eew32 = vd_eew === 2.U

  val funct6 = UInt(6.W)
  val rs1 = UInt(5.W)
  val rs2 = UInt(5.W)
  val rd = UInt(5.W)
  val vm = Bool()

  val head = Bool()
  val tail = Bool()
  val vat = UInt(vParams.vatSz.W)
  def vxrm = rm(1,0)
  def frm = rm
}

class ExecuteMicroOpWithData(nFUs: Int)(implicit p: Parameters) extends ExecuteMicroOp(nFUs) {
  val rmask   = UInt(dLenB.W)
  val wmask   = UInt(dLenB.W)

  val rvs1_data = UInt(dLen.W)
  val rvs2_data = UInt(dLen.W)
  val rvd_data  = UInt(dLen.W)
  val rvm_data  = UInt(dLen.W)

  val rvs1_elem = UInt(32.W)
  val rvs2_elem = UInt(32.W)
  val rvd_elem  = UInt(32.W)
}

/** Control carried with a block-pack product through the MX conversion latency. */
class BlockPackMetadata(egBits: Int) extends Bundle {
  val destinationEg = UInt(egBits.W)
  val slot = UInt(3.W)
  val productFlags = UInt(5.W)
}

/** FMA-to-converter transaction for one 16-element FP32 block. */
class BlockPackInputToken(dLen: Int, egBits: Int) extends Bundle {
  val product = UInt(dLen.W)
  val destinationEg = UInt(egBits.W)
  val slot = UInt(3.W)
  val productFlags = UInt(5.W)
}

/** Converter-to-FMA transaction; the converted FP4 bytes and their writeback data stay aligned. */
class BlockPackResultToken(packedBits: Int, egBits: Int) extends Bundle {
  val packed = UInt(packedBits.W)
  val destinationEg = UInt(egBits.W)
  val slot = UInt(3.W)
  val fflags = UInt(5.W)
}

class StoreDataMicroOp(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val use_stmask = Bool()
  val elem_size = UInt(2.W)
  val eidx = UInt(log2Ceil(maxVLMax).W)
  val eidx_mask = UInt(mLenB.W)
  val debug_id = UInt(debugIdSz.W)
  val tail = Bool()
  val vat = UInt(vParams.vatSz.W)
}

class LoadRespMicroOp(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val eidx_wmask = UInt(dLenB.W)
  val use_rmask = Bool()
  val wvd_eg = UInt(log2Ceil(egsTotal).W)
  val elem_size = UInt(2.W)
  val eidx = UInt(log2Ceil(maxVLMax).W)
  val tail = Bool()
  val debug_id = UInt(debugIdSz.W)
  val vat = UInt(vParams.vatSz.W)
}

class SpecialMicroOp(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val slide = Bool()
  val renv2 = Bool()
  val renvm = Bool()
  val eidx = UInt(log2Ceil(maxVLMax).W)
  val rvs2_eew = UInt(2.W)
  val sew = UInt(2.W)
  val vmu = Bool()
  val vl = UInt((1+log2Ceil(maxVLMax)).W)
  val tail = Bool()
}

class SpecialMicroOpWithData(implicit p: Parameters) extends SpecialMicroOp {
  val rvs2_data = UInt(dLen.W)
}

class PipeHazard(pipe_depth: Int)(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val eg = UInt(log2Ceil(egsTotal).W)
  val vat = UInt(vParams.vatSz.W)
  def eg_oh = UIntToOH(eg)
}

object EvuIdleHazards {
  val units = Seq("fp_fma", "fp_cmp")
  val kinds = Seq("raw_only", "war_only", "waw_only", "mixed")

  def buckets(contexts: Seq[UInt], issue: Bool): Seq[Bool] = {
    val mask = contexts.reduce(_ | _)
    Seq(mask === 1.U, mask === 2.U, mask === 4.U, PopCount(mask) > 1.U).map(_ && !issue)
  }

  def onlyDisjoint(unknown: Bool, writers: Seq[(Bool, Bool)]): Bool =
    !unknown && writers.map(_._1).reduce(_ || _) &&
      !writers.map { case (hit, disjoint) => hit && !disjoint }.reduce(_ || _)
}

object EvuFuPerf {
  val names = Seq("fp_fma", "fp_cmp", "fp_exp", "fp_xx8", "fp_mxfp", "int", "fp_div")
}

object EvuDispatchPerf {
  val names = Seq("load", "store", "special", "int", "fp_fma", "fp_cmp", "fp_exp",
    "fp_div", "fp_conv", "fp_xx8", "fp_mxfp")
}

object EvuSumLookahead {
  val names = Seq("owner_only", "empty", "reduction", "memory", "ordinary", "other", "eligible_cycles", "eligible_commands")
}

class EvuFuPerf extends Bundle {
  val issue = UInt(64.W)
  val busy = UInt(64.W) // An active sequencer or execution pipeline; excludes queue-only work.
  val dependencyWait = UInt(64.W)
  val operandWait = UInt(64.W)
  val feedbackWait = UInt(64.W)
  val permutationWait = UInt(64.W)
  val writebackWait = UInt(64.W)
  val executionWait = UInt(64.W)
  val queueWait = UInt(64.W)
  val dispatchBlocked = UInt(64.W)
  val idleWithWork = UInt(64.W)
  val readyArbitrationWait = UInt(64.W)
  val queueIdle = UInt(64.W)
  val resultSlotWait = UInt(64.W)
  val priorityIssues = UInt(64.W)
  val noWork = UInt(64.W)
  val loadWait = UInt(64.W)
  val forwardWait = UInt(64.W)
  val ordinaryFull = UInt(64.W)
  val ordinaryFullIdle = UInt(64.W)
  val reductionFull = UInt(64.W)
  val operandsReadyIdle = UInt(64.W)
  val eligibleIdle = UInt(64.W)
  val readyLosers = UInt(64.W)
  val bankReservation = UInt(64.W)
  val contextCycles = UInt(64.W)
  val dispatchReduction = UInt(64.W)
  val lookaheadEligible = UInt(64.W)
  val lookaheadIdle = UInt(64.W)
  val slideLookaheadEligible = UInt(64.W)
  val stages = Vec(EvuReductionStage.names.size, new EvuReductionPerf)
}

class EvuExecutionPerf extends Bundle {
  // Masks are combined across contexts before classifying a FU idle cycle.
  val idleHazards = Vec(EvuIdleHazards.units.size, Vec(EvuIdleHazards.kinds.size, UInt(64.W)))
  val amaxDisjointWawIdle = UInt(64.W)
  val amaxDisjointWawIssues = UInt(64.W)
  val intCandidateIdle = UInt(64.W)
  val intCandidateRaw = UInt(64.W)
  val intCandidateDestination = UInt(64.W)
  val intCandidateIndependent = UInt(64.W)
  val intSecondIssues = UInt(64.W)
  val intSecondOverlapIssues = UInt(64.W)
  val reductionReleaseFull = UInt(64.W)
  val reductionOwnerReuse = UInt(64.W)
  val reductionDirectLoads = UInt(64.W)
  val completionHeadWriteWait = UInt(64.W)
  val completionHeadTrackerWait = UInt(64.W)
  val completionHeadTransportWait = UInt(64.W)
  val dispatchBlocked = UInt(64.W)
  val dispatchQueueWait = Vec(EvuDispatchPerf.names.size, UInt(64.W))
  val dispatchSecondIssues = UInt(64.W)
  val sumLookahead = Vec(EvuSumLookahead.names.size, UInt(64.W))
  val vectorForwards = UInt(64.W)
  val loadForwardOperands = UInt(64.W)
  val vectorForwardNewer = UInt(64.W)
  val fmaIssue = UInt(64.W)
  val fmaNoWork = UInt(64.W)
  val fmaOperandWait = UInt(64.W)
  val fmaFeedbackWait = UInt(64.W)
  val fmaInterleave = UInt(64.W)
  val reductionFull = UInt(64.W)
  val expIssue = UInt(64.W)
  val divIssue = UInt(64.W)
  val dependencyWait = UInt(64.W)
  val operandWait = UInt(64.W)
  val feedbackWait = UInt(64.W)
  val permutationWait = UInt(64.W)
  val writebackWait = UInt(64.W)
  val executionWait = UInt(64.W)
  val earlyOperandReads = UInt(64.W)
  val packSlotCandidates = UInt(64.W)
  val packSlotIssues = UInt(64.W)
  val packDesc = new EvuPackDescPerf
  val reductionPrefetches = UInt(64.W)
  val byFu = Vec(EvuFuPerf.names.size, new EvuFuPerf)
  val byOp = Vec(EvuOpClass.names.size, new EvuOpPerf)
}

class SequencerHazard(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val vat = UInt(vParams.vatSz.W)
  val rintent = UInt(egsTotal.W)
  val wintent = UInt(egsTotal.W)
}


class InstructionHazard(implicit p: Parameters) extends CoreBundle()(p) with HasVectorParams {
  val vat = UInt(vParams.vatSz.W)
  val rintent = UInt(32.W)
  val wintent = UInt(32.W)
}
