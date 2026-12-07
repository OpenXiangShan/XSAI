package xiangshan.evu

import chisel3._
import chisel3.util._
import xiangshan.evu.common.VectorConsts
import xiangshan.evu.insns._

/** Family 7 uses a scalar descriptor to name the second VRF operand and matrix mode.
  * Both matrix hosts operate on one 512-bit register group.
  */
object EvuNative {
  val opcode = 0x7e
  def contains(op: UInt): Bool = op === opcode.U
  def family(desc: UInt): UInt = desc(7, 5)
  def mode(desc: UInt): UInt = desc(15, 8)
  private def isDot(m: UInt): Bool = m >= 24.U && m <= 26.U

  def valid(desc: UInt, vd: UInt, vs2: UInt, vl: UInt): Bool = {
    val m = mode(desc)
    val lengthOK = Mux(isDot(m), vl === 32.U, vl >= 1.U && vl <= 16.U)
    !desc(63, 16).orR && family(desc) === 7.U && m >= 16.U && m <= 28.U &&
      lengthOK && vd =/= desc(4, 0) && vd =/= vs2
  }

  def encode(cmd: EvuCommand): UInt = {
    val slot = Mux(isDot(mode(cmd.base)), 0.U, 7.U)
    Cat(slot.pad(6), true.B, cmd.vs2, cmd.base(4,0), 7.U(3.W), cmd.vd, VectorConsts.opcVector)
  }

  def instructions(families: Set[Int]): Seq[VectorInstruction] = families.toSeq.sorted.map { f =>
    (new VectorInstruction {
      val props = Seq(F6(f.U(6.W)), F3(7.U(3.W)), SEW(2.U), ReadsVS1.Y,
        ReadsVS2.Y, ReadsVD.Y, SetsWMask.N)
    }).iterative
  }
}
