package openLLC.unittest

import openLLC._
import CHICode._

/** A CopyBack's DBID must stay allocated until all of its write data has arrived (CHI E.b 2.6.3).
  *
  * Why the code before the fix is wrong: the entry's reqID is the DBID, but the entry did not wait for the data:
  * {{{
  *   val will_free_vec = buffer.map(e => e.valid && e.state.w_datRsp && e.state.s_comp && e.state.w_compack &&
  *     e.state.w_snpRsp && e.state.w_comp && e.state.s_urgentRead)
  * }}}
  * For a CopyBack, sending CompDBIDResp sets s_comp, the last missing term, so the entry is freed one cycle later:
  * {{{
  *    RN0                                   HN                                RN1
  *     |---------- WriteBackFull A --------->|                                 |
  *     |<---- CompDBIDResp, DBID = 0x31 -----|                                 |
  *     |                                     * <== BUG: frees reqID 0x31       |
  *     |                                     |                                 |
  *     |                                     * the reqID counter wraps around  |
  *     |                                     |                                 |
  *     |                                     |<------- WriteCleanFull B -------|   gets reqID 0x31 again
  *     |                                     |--- CompDBIDResp, DBID = 0x31 -->|
  *     |--- CopyBackWrData A, TxnID = 0x31 ->|                                 |   late, but legal
  *     |                                     * <== takes A's data as B's:      |
  *     |                                     |     B's own data is lost        |
  * }}}
  * (WriteBackFull A hits in the LLC, so no refill entry holds the reqID either.)
  *
  * The freed entry also no longer blocks requests to A (blockByResp), so A can be snooped between CompDBIDResp and
  * the write data, which CHI E.b 4.11.2 forbids.
  *
  * The test sends the data late, as CHI allows, and checks that the entry is still there.
  */
class ResponseUnitSpec extends UnitSpec {
  /** With the buffer watchdog on (enablePerf, the default of OpenLLCParam) */
  private val withWatchdog = p.alterPartial { case OpenLLCParamKey => p(OpenLLCParamKey).copy(enablePerf = true) }

  private val (tag, set_, reqID) = (0x2345, 3, 0x31)

  private def live(dut: ResponseUnit): Int = dut.io.respInfo.count(e => isSet(e.valid) && get(e.bits.tag) == tag)

  /** MainPipe allocates an entry; returns the opcode of the completion sent to the RN */
  private def alloc(dut: ResponseUnit, opcode: Int, miss: Boolean, waitAck: Boolean): BigInt = {
    restart(dut, dut.io)
    set(dut.io.txrsp.ready, true)
    val a = dut.io.fromMainPipe.alloc_s4
    set(a.valid, true)
    set(a.bits.is_miss, miss)
    set(a.bits.task.chiOpcode, opcode)
    set(a.bits.task.reqID, reqID)
    set(a.bits.task.tag, tag)
    set(a.bits.task.set, set_)
    set(a.bits.state.s_urgentRead, true)
    set(a.bits.state.w_datRsp, true)
    set(a.bits.state.w_snpRsp, true)
    set(a.bits.state.w_comp, true)
    set(a.bits.state.w_compack, !waitAck)
    dut.clock.step()
    set(a.valid, false)
    for (_ <- 0 until 10 if !isSet(dut.io.txrsp.valid)) dut.clock.step()
    assert(isSet(dut.io.txrsp.valid), "no completion was sent")
    val rsp = get(dut.io.txrsp.bits.chiOpcode)
    dut.clock.step()
    rsp
  }

  /** beats: (cycle after the completion, DataID, TxnID) */
  private def copyBack(dut: ResponseUnit, name: String, opcode: Int, miss: Boolean, resp: Int, beats: Seq[(Int, Int, Int)]): Unit = {
    check(s"$name: completion opcode", alloc(dut, opcode, miss, waitAck = false), Rsp.CompDBIDResp)
    val dat = dut.io.rnRxdat
    val last = beats.map(_._1).max
    for (c <- 1 to last) {
      // before the fix: 0 entries, already in cycle 1
      assert(live(dut) == 1, s"$name: the entry was freed $c cycles after CompDBIDResp; the last data beat comes after $last")
      val beat = beats.find(_._1 == c)
      set(dat.valid, beat.isDefined)
      beat.foreach { case (_, dataID, txnID) =>
        set(dat.bits.opcode, Dat.CopyBackWrData)
        set(dat.bits.txnID, txnID)
        set(dat.bits.dataID, dataID)
        set(dat.bits.resp, resp)
      }
      dut.clock.step()
    }
    set(dat.valid, false)
    dut.clock.step(2)
    assert(live(dut) == 0, s"$name: the entry was not freed after the last data beat")
  }

  "ResponseUnit" should "keep a CopyBack's DBID until all of its WriteData" in {
    simulate(new ResponseUnit) { dut =>
      copyBack(dut, "WriteBackFull", Req.WriteBackFull, false, Resp.UD_PD, Seq((40, 0, reqID), (120, 2, reqID)))
      copyBack(dut, "WriteBackFull cancelled by a snoop, beats reversed", Req.WriteBackFull, false, Resp.I,
        Seq((30, 2, reqID), (90, 0, reqID)))
      copyBack(dut, "WriteCleanFull with another transaction's beat in between", Req.WriteCleanFull, false, Resp.UD_PD,
        Seq((10, 0, reqID), (50, 2, reqID + 1), (100, 2, reqID)))
      copyBack(dut, "WriteEvictOrEvict miss", Req.WriteEvictOrEvict, true, Resp.UC, Seq((25, 0, reqID), (80, 2, reqID)))

      // control: a WriteEvictOrEvict that hits gets Comp, sends no data and waits only for its CompAck
      check("WriteEvictOrEvict hit: completion opcode", alloc(dut, Req.WriteEvictOrEvict, false, waitAck = true), Rsp.Comp)
      dut.clock.step(10)
      assert(live(dut) == 1, "WriteEvictOrEvict hit: freed before its CompAck")
      set(dut.io.rnRxrsp.valid, true)
      set(dut.io.rnRxrsp.bits.opcode, Rsp.CompAck)
      set(dut.io.rnRxrsp.bits.txnID, reqID)
      dut.clock.step()
      set(dut.io.rnRxrsp.valid, false)
      dut.clock.step(2)
      assert(live(dut) == 0, "WriteEvictOrEvict hit: not freed after its CompAck")
    }
  }

  // An entry that waits for a CopyBack's data waits for the RN, which may take any time (CHI E.b 2.6.3): the
  // watchdog that reports buffer leaks must not count that time. Before the fix it asserted "ResponseBuf Leak"
  // 20000 cycles after CompDBIDResp.
  it should "not report a leak while a CopyBack's data is late" in {
    simulate(new ResponseUnit()(withWatchdog)) { dut =>
      copyBack(dut, "WriteBackFull, data after 25000 cycles", Req.WriteBackFull, false, Resp.UD_PD,
        Seq((24990, 0, reqID), (25000, 2, reqID)))
    }
  }
}
