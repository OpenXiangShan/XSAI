package xiangshan.backend.decode

import chisel3._
import chisel3.util.BitPat
import freechips.rocketchip.util.uintToBitPat
import xiangshan.{SelImm, SrcType, UopSplitType}
import xiangshan.backend.fu.FuType
import xiangshan.evu.EvuEncoding

/** XV uses custom0, funct7 for the operation and funct3 for the SEW. */
object EvuDecoder extends DecodeConstants {
  override val decodeArray: Array[(BitPat, XSDecodeBase)] = EvuEncoding.forms.map { form =>
    val bits = String.format("%7s", Integer.toBinaryString(form.f7)).replace(' ', '0')
    val pattern = BitPat("b" + bits + "??????????" + form.cpuF3 + "?????0001011")
    pattern -> XSDecode(if (form.gpr1) SrcType.reg else SrcType.no,
      if (form.gpr2) SrcType.reg else SrcType.no, SrcType.X, FuType.evu,
      form.f7.U, SelImm.IMM_EVU, UopSplitType.X, xWen = form.config,
      noSpec = form.serialize, blockBack = form.serialize)
  }.toArray
}
