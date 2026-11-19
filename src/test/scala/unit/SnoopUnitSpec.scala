package openLLC.unittest

import openLLC._
import CHICode._

/** A replacement snoop (for a snoop-filter victim) must not overlap another transaction to the same line.
  *
  * Why the code before the fix is wrong: the snoop waited only for a read or MakeUnique that still owes its CompAck:
  * {{{
  *   s.valid && a.replSnp && sameAddr(a, s.bits) && !s.bits.w_compack &&
  *   (s.bits.opcode === ReadNotSharedDirty || s.bits.opcode === ReadUnique || s.bits.opcode === MakeUnique)
  * }}}
  * Any other transaction to the line was ignored. A CopyBack:
  * {{{
  *    RN0                                     HN
  *     |----------- WriteBackFull X ---------->|
  *     |<----- SnpUnique X (replacement) ------|   <== BUG: X is still in ResponseUnit
  *     |<----------- CompDBIDResp X -----------|   <== forbidden while a snoop to X is pending (E.b 4.11.2)
  * }}}
  * A CMO:
  * {{{
  *    RN1                       HN                                      RN2
  *     |----- CleanShared X ---->|                                       |
  *     |                         |----------- SnpCleanShared X --------->|
  *     |                         |------ SnpUnique X (replacement) ----->|   <== BUG: the first snoop is unanswered
  * }}}
  *
  * The test checks that the snoop stays in SnoopUnit until the entry for its line is gone.
  */
class SnoopUnitSpec extends UnitSpec {
  private val (x, y) = (0x12345, 0x777)

  /** A snoop for tag `x`, set 1 arrives in cycle 2; a response entry is live in cycles [from, to).
    * Returns the cycle the snoop is sent.
    */
  private def sentAt(dut: SnoopUnit, opcode: Int, from: Int, to: Int, tag: Int = x, set_ : Int = 1, replSnp: Boolean = true,
    txsnpReadyAt: Int = 0): Int = {
    restart(dut, dut.io)
    var sent = Seq.empty[Int]
    val e = dut.io.respInfo(0)
    for (c <- 0 until 60) {
      set(e.valid, c >= from && c < to)
      set(e.bits.tag, tag)
      set(e.bits.set, set_)
      set(e.bits.opcode, opcode)
      set(e.bits.reqID, 0x10)
      set(e.bits.w_compack, true)
      set(dut.io.in.valid, c == 2)
      set(dut.io.in.bits.tag, x)
      set(dut.io.in.bits.set, 1)
      set(dut.io.in.bits.replSnp, replSnp)
      set(dut.io.in.bits.chiOpcode, Snp.SnpUnique)
      set(dut.io.in.bits.reqID, 0x40)
      set(dut.io.out.ready, c >= txsnpReadyAt)
      if (isSet(dut.io.out.valid) && c >= txsnpReadyAt) sent = sent :+ c
      dut.clock.step()
    }
    assert(sent.size == 1, s"the snoop was sent ${sent.size} times")
    sent.head
  }

  "SnoopUnit" should "hold replacement snoops while the line is in the ResponseUnit" in {
    simulate(new SnoopUnit) { dut =>
      def held(name: String, at: Int, until: Int): Unit =
        assert(at >= until, s"$name: the snoop was sent in cycle $at, but the entry is live until cycle $until")
      // before the fix, all four snoops were sent while the entry was still live
      held("WriteBackFull", sentAt(dut, Req.WriteBackFull, 0, 20), 20)
      held("CleanShared", sentAt(dut, Req.CleanShared, 0, 40), 40)
      held("CleanShared, snoop buffered", sentAt(dut, Req.CleanShared, 0, 40, txsnpReadyAt = 10), 40)
      held("CleanShared allocated after the snoop is buffered", sentAt(dut, Req.CleanShared, 5, 40, txsnpReadyAt = 10), 40)
      // controls: no delay
      check("entry for another tag", sentAt(dut, Req.CleanShared, 0, 40, tag = y), 2)
      check("entry for another set", sentAt(dut, Req.CleanShared, 0, 40, set_ = 2), 2)
      check("request snoop", sentAt(dut, Req.CleanShared, 0, 40, replSnp = false), 2)
    }
  }
}
