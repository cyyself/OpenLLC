package openLLC.unittest

import coupledL2.tl2chi._
import openLLC._
import CHICode._

class MMIODivergerSpec extends UnitSpec {

  private def start(dut: MMIODiverger): Unit = {
    restart(dut, dut.io)
    dut.io.in.foreach(in => set(in.rx.rsp.ready, true))
    dut.io.out.cache.foreach { c => set(c.tx.req.ready, true); set(c.tx.dat.ready, true) }
    set(dut.io.out.uncache.tx.req.ready, true)
    set(dut.io.out.uncache.tx.dat.ready, true)
  }

  /** RN 1 sends an MMIO ReadNoSnp; returns the number of ReadReceipts it gets */
  private def readReceipts(dut: MMIODiverger, order: Int): Int = {
    start(dut)
    val req = dut.io.in(1).tx.req
    set(req.valid, true)
    set(req.bits.opcode, Req.ReadNoSnp)
    set(req.bits.txnID, 0x801) // bit 11: MMIO
    set(req.bits.srcID, 1)
    set(req.bits.order, order)
    var n, forwarded = 0
    for (_ <- 0 until 10) {
      if (isSet(dut.io.out.uncache.tx.req.valid)) forwarded += 1
      val rsp = dut.io.in(1).rx.rsp
      if (isSet(rsp.valid) && get(rsp.bits.opcode) == Rsp.ReadReceipt) n += 1
      val fire = isSet(req.valid) && isSet(req.ready)
      dut.clock.step()
      if (fire) set(req.valid, false)
    }
    assert(forwarded == 1, s"the read was sent to the SN $forwarded times")
    n
  }

  /** RN 1 sends write data; returns (sent to the SN, sent to a cache slice) */
  private def writeData(dut: MMIODiverger, opcode: Int): (Boolean, Boolean) = {
    start(dut)
    val dat = dut.io.in(1).tx.dat
    set(dat.valid, true)
    set(dat.bits.opcode, opcode)
    set(dat.bits.txnID, 5)
    set(dat.bits.srcID, 1)
    (isSet(dut.io.out.uncache.tx.dat.valid), isSet(dut.io.out.cache(1).tx.dat.valid))
  }

  // Only a request with an ordering requirement gets a ReadReceipt (CHI E.b 2.8.5).
  //
  // Why the code before the fix is wrong: it did not look at the request's Order field:
  //   receiptQueue.io.enq.valid := io.out.uncache.tx.req.fire && io.out.uncache.tx.req.bits.opcode === ReadNoSnp
  //
  //    RN1                                 HN                          SN
  //     |--- ReadNoSnp, Order = 0 (none) -->|                           |
  //     |                                   |-------- ReadNoSnp ------->|
  //     |<---------- ReadReceipt -----------|                           |   <== BUG: RN1 did not ask for order
  //     |<-------------------------- CompData --------------------------|
  "MMIODiverger" should "return a ReadReceipt only for an ordered ReadNoSnp" in {
    simulate(new MMIODiverger) { dut =>
      check("ReadReceipts for an ordered read", readReceipts(dut, order = 3), 1) // control
      // before the fix: 1
      check("ReadReceipts for an unordered read", readReceipts(dut, order = 0), 0)
    }
  }

  // The data of an MMIO write must go to the SN, whichever opcode it has.
  //
  // Why the code before the fix is wrong: an MMIO write can also end with WriteDataCancel or NCBWrDataCompAck, but only
  // one opcode was taken as MMIO write data:
  //   def datFromMMIO(dat: CHIDAT): Bool = dat.opcode === NonCopyBackWrData
  //
  //    RN1                          MMIODiverger                       cache slice         SN
  //     |----------- MMIO write --------->|                                 |               |
  //     |                                 |------------------- MMIO write ----------------->|
  //     |<------------------------------- DBIDResp, DBID = 5 -------------------------------|
  //     |--- WriteDataCancel, TxnID = 5 ->|                                 |               |
  //     |                                 |--- WriteDataCancel, TxnID = 5 ->|               |   <== BUG: must go to the SN
  //     |                                 |                                 *               |   takes 5 as its own reqID
  //     |                                 |                                 |               *   waits for ever for the data
  it should "send all MMIO write data to the SN" in {
    simulate(new MMIODiverger) { dut =>
      val (toSN, toSlice) = ((true, false), (false, true))
      for ((name, opcode, expected) <- Seq(
        ("NonCopyBackWrData (control)", Dat.NonCopyBackWrData, toSN),
        ("CopyBackWrData (control)", Dat.CopyBackWrData, toSlice),
        ("SnpRespData (control)", Dat.SnpRespData, toSlice),
        ("WriteDataCancel", Dat.WriteDataCancel, toSN),
        ("NCBWrDataCompAck", Dat.NCBWrDataCompAck, toSN)
      )) {
        val got = writeData(dut, opcode)
        // before the fix: (false, true) for WriteDataCancel and NCBWrDataCompAck
        assert(got == expected, s"$name: (to the SN, to a cache slice)")
      }
    }
  }

  // The HN only forwards this data, so its SrcID must stay the RN's.
  //
  // Why the code before the fix is wrong: SNLinkMonitor had the same datFromMMIO as above, and replaced the SrcID of
  // everything else with its own node ID:
  //
  //    RN1 (1)                             HN (3)                                SN
  //       |---- WriteDataCancel, SrcID = 1 -->|                                   |
  //       |                                   |---- WriteDataCancel, SrcID = 3 -->|   <== BUG: must be 1
  "SNLinkMonitor" should "keep the RN's SrcID in all MMIO write data" in {
    simulate(new SNLinkTop) { dut =>
      for ((name, opcode) <- Seq(
        "NonCopyBackWrData (control)" -> Dat.NonCopyBackWrData,
        "WriteDataCancel" -> Dat.WriteDataCancel,
        "NCBWrDataCompAck" -> Dat.NCBWrDataCompAck
      )) {
        restart(dut, dut.io)
        set(dut.io.nodeID, 3)
        set(dut.io.snDat.ready, true)
        val dat = dut.io.hn.tx.dat
        set(dat.valid, true)
        set(dat.bits.opcode, opcode)
        set(dat.bits.srcID, 1)
        for (_ <- 0 until 100 if !isSet(dut.io.snDat.valid)) dut.clock.step()
        assert(isSet(dut.io.snDat.valid), s"$name did not reach the SN")
        // before the fix: 3 for WriteDataCancel and NCBWrDataCompAck
        check(s"$name: SrcID", get(dut.io.snDat.bits.srcID), 1)
      }
    }
  }
}
