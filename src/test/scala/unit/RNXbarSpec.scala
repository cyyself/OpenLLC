package openLLC.unittest

import openLLC._
import CHICode._

/** "Home must only set RetToSrc on the Snoop request to a single Request Node" (CHI E.b 4.9).
  *
  * Why the code before the fix is wrong: every snooped RN got a copy of the same flit, RetToSrc included:
  * {{{
  *   in.valid := req.valid && mask(j)
  *   in.bits  := req.bits
  * }}}
  * Here RN0 and RN2 hold X in SC, and the LLC does not have it:
  * {{{
  *    RN1                     HN                                  RN0                     RN2
  *     |----- ReadUnique X --->|                                   |                       |
  *     |                       |---- SnpUnique X, RetToSrc = 1 --->|                       |
  *     |                       |---------------- SnpUnique X, RetToSrc = 1 --------------->|   <== BUG: must be 0
  *     |                       |<--------- SnpRespData X ----------|                       |
  *     |                       |<--------------------- SnpRespData X ----------------------|   the same data again
  * }}}
  *
  * The snoops leave at different times when an RN stalls, so the test also checks that the RN asked for the data stays
  * the same until all of them are sent.
  */
class RNXbarSpec extends UnitSpec {

  /** Snoop the RNs in `targets`; RN i is ready from cycle readyAt(i). Returns the RNs that got RetToSrc = 1. */
  private def snoop(dut: RNXbar, targets: Set[Int], retToSrc: Boolean, readyAt: Seq[Int] = Seq(0, 0, 0)): Set[Int] = {
    restart(dut, dut.io)
    val snp = dut.io.out(0).rx.snp
    set(snp.valid, true)
    set(snp.bits.opcode, Snp.SnpUnique)
    set(snp.bits.retToSrc, retToSrc)
    for (i <- 0 until 3) set(dut.io.snpMasks(0)(i), targets(i))
    var reached, withData = Seq.empty[Int]
    for (c <- 0 until 20) {
      for (i <- 0 until 3) set(dut.io.in(i).rx.snp.ready, c >= readyAt(i))
      for (i <- 0 until 3 if c >= readyAt(i) && isSet(dut.io.in(i).rx.snp.valid)) {
        reached = reached :+ i
        if (isSet(dut.io.in(i).rx.snp.bits.retToSrc)) withData = withData :+ i
      }
      val accepted = isSet(snp.valid) && isSet(snp.ready)
      dut.clock.step()
      if (accepted) set(snp.valid, false)
    }
    assert(reached.sorted == targets.toSeq.sorted, "RNs that were snooped")
    withData.toSet
  }

  "RNXbar" should "set RetToSrc in the snoop to one RN only" in {
    simulate(new RNXbar) { dut =>
      def one(name: String, got: Set[Int], expected: Int): Unit = assert(got == Set(expected), s"$name: RNs with RetToSrc = 1")
      // before the fix, every snooped RN got RetToSrc = 1
      one("RN0 and RN2", snoop(dut, Set(0, 2), true), 0)
      one("RN0 and RN2, RN0 stalled", snoop(dut, Set(0, 2), true, Seq(8, 0, 0)), 0)
      one("all RNs, RN1 and RN2 stalled", snoop(dut, Set(0, 1, 2), true, Seq(0, 6, 10)), 0)
      // controls
      one("RN1 only", snoop(dut, Set(1), true), 1)
      assert(snoop(dut, Set(0, 1, 2), false).isEmpty, "RetToSrc was set in a snoop without it")
    }
  }
}
