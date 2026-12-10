// SPDX-FileCopyrightText: 2026 "Everybody"
//
// SPDX-License-Identifier: MIT

package vexiiriscv.execute

import spinal.core._
import spinal.lib._
import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import vexiiriscv.riscv._
import vexiiriscv.riscv.Riscv

class ConditionalZeroPlugin(val layer: LaneLayer,
                            val executeAt: Int = 0,
                            val wbAt: Int = 0)  extends ExecutionUnitElementSimple(layer) {
  val RESULT = Payload(Bits(Riscv.XLEN bits))
  val EQ = Payload(Bool())

  val logic = during setup new Logic {
    awaitBuild()
    import SrcKeys._
    import ZbaPlugin._

    val wb = newWriteback(ifp, wbAt)
    add(Rvi.CZERO_EQZ).srcs(SRC1.RF, SRC2.RF).decode(EQ -> True)
    add(Rvi.CZERO_NEZ).srcs(SRC1.RF, SRC2.RF).decode(EQ -> False)

    uopRetainer.release()

    val execute = new el.Execute(executeAt) {
      val rs1 = up(el(IntRegFile, RS1))
      val rs2 = up(el(IntRegFile, RS2))

      RESULT := rs1.andMask(!(rs2.orR ^ EQ))
    }

    val format = new el.Execute(wbAt) {
      wb.valid := SEL
      wb.payload := RESULT
    }
  }
}
