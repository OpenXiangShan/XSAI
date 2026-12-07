package xiangshan.evu

import chisel3._
import chisel3.experimental.dataview._
import chisel3.util.log2Ceil

/** Parameters for the first external long-vector integration slice. */
case class EvuParams(
    enable:          Boolean = false,
    enableDifftest:   Boolean = false,
    vlenBits:        Int = 4096,
    dlenBits:        Int = 512,
    mlenBits:        Int = 512,
    vectorRegs:      Int = 32,
    lanes:              Int = 8,
    // Eight lanes of four 64-bit, 1RW banks retain the 16 KiB VRF.
    vrfBanks:           Int = 4,
    dispatchDepth:      Int = 4,
    loadIssueDepth:     Int = 8,
    storeIssueDepth:    Int = 8,
    executeIssueDepth:  Int = 8,
    specialIssueDepth:  Int = 8,
    loadInflightDepth:  Int = 32,
    loadResponseDepth:  Int = 32,
    maxMemOutstanding:  Int = 8,
    memoryCommandDepth: Int = 4,
    commandDepth:       Int = 32,
    egChaining: Boolean = true,
    vmuLineCoalescing: Boolean = true,
    splitFpIssue: Boolean = true,
    parallelFp32Div: Boolean = true,
    reductionContexts: Int = 2,
    fmaOrdinaryContexts: Int = 2,
    scalarInstructions: Boolean = true,
    decoupledAmuIssue: Boolean = true,
    completionLookahead: Boolean = true,
    interleaveReductions: Boolean = true,
    fp32MinMaxTree: Boolean = true,
    singleGroupMinMax: Boolean = true,
    alignedSlide: Boolean = true,
    singleGroupSlide: Boolean = true,
    crossInstructionPrefetch: Boolean = true,
    slidePrefetch: Boolean = true,
    extendedResultForwarding: Boolean = true,
    shortResultForwarding: Boolean = true,
    matrixOperandFormats: Boolean = false,
    packedE4M3Product: Boolean = false
) {
  require(!matrixOperandFormats || (splitFpIssue && vlenBits == 4096 && dlenBits == 512))
  require(!packedE4M3Product || (splitFpIssue && vlenBits == 4096 && dlenBits == 512))
  require(vlenBits > 0 && vlenBits   % 8 == 0)
  require(dlenBits > 0 && dlenBits   % 8 == 0 && vlenBits > dlenBits && vlenBits % dlenBits == 0)
  require(mlenBits >= 16 && mlenBits % 8 == 0 && mlenBits <= dlenBits && dlenBits % mlenBits == 0)
  require(((mlenBits / 8) & ((mlenBits / 8) - 1)) == 0)
  require(vectorRegs == 32, "The xv.* instruction format addresses 32 EVU registers")
  require(lanes > 0 && dlenBits % lanes == 0)
  // Each 64-bit lane slice packs byte, halfword or word elements.
  // Lane width is independent of the maximum 32-bit element width.
  require(dlenBits / lanes == 64, "EVU currently requires 64-bit lane slices")
  require(vrfBanks >= 2 && (vrfBanks & (vrfBanks - 1)) == 0,
    "EVU requires a power-of-two number of VRF banks per lane")
  require((vlenBits / dlenBits) * vectorRegs % vrfBanks == 0,
    "EVU element groups must divide evenly across VRF banks")
  require(dispatchDepth > 0 && loadIssueDepth > 0 && storeIssueDepth > 0)
  require(executeIssueDepth > 0 && specialIssueDepth > 0)
  require(loadInflightDepth >= maxMemOutstanding)
  require(loadResponseDepth >= maxMemOutstanding)
  // VMU line transactions are remapped onto the HBL2 source pool.
  require(maxMemOutstanding >= 8 && (maxMemOutstanding & (maxMemOutstanding - 1)) == 0)
  require(commandDepth > 0)
  require(memoryCommandDepth >= 1 && memoryCommandDepth <= 4 && memoryCommandDepth <= commandDepth)
  require(commandDepth <= 32 && (commandDepth & (commandDepth - 1)) == 0,
    "EVU job IDs must fit the Saturn VAT space and wrap at a power of two")
  require(reductionContexts >= 1 && reductionContexts <= 4)
  require(fmaOrdinaryContexts >= 1 && fmaOrdinaryContexts <= 2)

  val vrfBankCount: Int = vrfBanks
  val vlenBytes:     Int = vlenBits / 8
  val dlenBytes:     Int = dlenBits / 8
  val mlenBytes:     Int = mlenBits / 8
  val memoryTagWidth: Int = log2Ceil(maxMemOutstanding)
  val regIndexWidth: Int = log2Ceil(vectorRegs)
  val laneBits:      Int = dlenBits / lanes
  val translationPages: Int = (8 * vlenBytes + 4095) / 4096 + 1
}

/** Translations checked before retirement, retained separately for each command. */
class EvuPageMap(p: EvuParams) extends Bundle {
  val enabled = Bool()
  val base = UInt(64.W)
  val length = UInt(32.W)
  val ppn = Vec(p.translationPages, UInt(52.W))
}

object EvuFault {
  val None = 0.U(4.W)
  val Illegal = 1.U(4.W)
  val Access = 2.U(4.W)
  val Page = 3.U(4.W)
  val Misaligned = 4.U(4.W)
  val Capacity = 5.U(4.W)
  val Bus = 6.U(4.W)
  val Flushed = 7.U(4.W)
}

class EvuCommand(p: EvuParams) extends Bundle {
  val pc = UInt(64.W)
  val config = new EvuExecutionConfig(p)
  val opcode = UInt(8.W)
  val sew    = UInt(3.W)
  val vd     = UInt(p.regIndexWidth.W)
  val vs1    = UInt(p.regIndexWidth.W)
  val vs2    = UInt(p.regIndexWidth.W)
  val vl     = UInt(log2Ceil(p.vlenBits + 1).W)
  val base   = UInt(64.W)
  val stride = SInt(32.W)
  val length = UInt(32.W)
  val aux    = UInt(8.W)
  val write  = Bool()
  val chain  = Bool()
  val jobId  = UInt(log2Ceil(p.commandDepth).W)
  val epoch  = UInt(2.W)
  val pageMap = new EvuPageMap(p)
}

/** Result returned to CSR logic after the CPU associates the ordered outcome with its PC. */
class EvuStatus extends EvuCommandOutcome {
  val pc = UInt(64.W)
  def outcome: EvuCommandOutcome = this.viewAsSupertype(new EvuCommandOutcome)
}

/** Standalone clients receive command identity as well as architectural status. */
class EvuClientResult(p: EvuParams, cpuOwnedPc: Boolean) extends EvuCommandOutcome {
  val pc = Option.when(!cpuOwnedPc)(UInt(64.W))
  val opcode = Option.when(!cpuOwnedPc)(UInt(8.W))
  val vd = Option.when(!cpuOwnedPc)(UInt(p.regIndexWidth.W))
  val epoch = Option.when(!cpuOwnedPc)(UInt(2.W))
  val jobId = Option.when(!cpuOwnedPc)(UInt(log2Ceil(p.commandDepth).W))
}

/** Execution-unit result, before ordering and epoch checks in the EVU command table. */
class EvuCompletion(p: EvuParams) extends EvuStatus {
  val opcode = UInt(8.W)
  val vd = UInt(p.regIndexWidth.W)
  val jobId = UInt(log2Ceil(p.commandDepth).W)
  val epoch = UInt(2.W)
}
