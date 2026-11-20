package openLLC.unittest

import openLLC._
import CHICode._

/** Write data to the SN: SrcID = the node that sent the write request, TgtID = the node that sent the DBID (CHI E.b
  * 2.6.3, Table 3-1).
  *
  * Why the code before the fix is wrong: MMIOMerger passed the write data of both paths unchanged, and the fields
  * that it got were not those of the request:
  *
  * A write-back from a cache slice. SNLinkMonitor sends the request with SrcID = the HN's node ID, but MemUnit
  * sent the data with the TgtID that the RN had used for the HN. These differ in the dual-core TestTop, where the
  * HN is node 2 and the RNs address it as node 33:
  * {{{
  *   HN (2)                                             SN (9)
  *      |------- WriteNoSnpFull, SrcID = 2 ---------------->|
  *      |<------ DBIDResp, DBID = 7 ------------------------|
  *      |------- NonCopyBackWrData, SrcID = 33, TxnID = 7 ->|   <== BUG: must be 2: no write with this SrcID
  * }}}
  * An MMIO write from an RN. RNLinkMonitor gives the RN every response with SrcID = the HN, so the RN sends its
  * data to the HN, which forwards it as it is:
  * {{{
  *    RN1 (1)                                 HN (3)                                 SN (9)
  *       |--- WriteNoSnpPtl, TxnID = 0x812 ---->|------------------------------------>|
  *       |<-- DBIDResp, SrcID = 3, DBID = 5 ----|<-- DBIDResp, SrcID = 9, DBID = 5 ---|
  *       |--- NonCopyBackWrData, TgtID = 3 ---->|--- NonCopyBackWrData, TgtID = 3 --->|   <== BUG: must be 9
  * }}}
  */
class MMIOMergerSpec extends UnitSpec {
  private val (hn, rnTgt, sn, rn) = (2, 33, 9, 1)

  private def start(dut: MMIOMerger): Unit = {
    restart(dut, dut.io)
    set(dut.io.nodeID, hn)
    set(dut.io.out.tx.req.ready, true)
    set(dut.io.out.tx.dat.ready, true)
    set(dut.io.in.uncache.rx.rsp.ready, true)
    set(dut.io.in.cache.rx.rsp.ready, true)
  }

  "MMIOMerger" should "send a cache write-back's data with the HN's node ID" in {
    simulate(new MMIOMerger) { dut =>
      start(dut)
      val dat = dut.io.in.cache.tx.dat
      set(dat.valid, true)
      set(dat.bits.opcode, Dat.NonCopyBackWrData)
      set(dat.bits.txnID, 7)
      set(dat.bits.srcID, rnTgt)
      set(dat.bits.tgtID, sn)
      assert(isSet(dut.io.out.tx.dat.valid), "the data does not go to the SN")
      // before the fix: 33
      checkAll("SrcID" -> (get(dut.io.out.tx.dat.bits.srcID), hn), "TgtID" -> (get(dut.io.out.tx.dat.bits.tgtID), sn))
    }
  }

  it should "send an MMIO write's data to the SN that gave the DBID" in {
    simulate(new MMIOMerger) { dut =>
      for (opcode <- Seq(Rsp.DBIDResp, Rsp.CompDBIDResp)) {
        start(dut)
        val rsp = dut.io.out.rx.rsp
        set(rsp.valid, true)
        set(rsp.bits.opcode, opcode)
        set(rsp.bits.txnID, 0x812) // bit 11: MMIO
        set(rsp.bits.srcID, sn)
        set(rsp.bits.tgtID, rn)
        set(rsp.bits.dbID, 5)
        assert(isSet(dut.io.in.uncache.rx.rsp.valid) && isSet(rsp.ready), "the DBID does not go to the RN")
        dut.clock.step()
        set(rsp.valid, false)
        dut.clock.step(3)
        val dat = dut.io.in.uncache.tx.dat
        set(dat.valid, true)
        set(dat.bits.opcode, Dat.NonCopyBackWrData)
        set(dat.bits.txnID, 5)
        set(dat.bits.srcID, rn)
        set(dat.bits.tgtID, 3)
        assert(isSet(dut.io.out.tx.dat.valid), "the data does not go to the SN")
        // before the fix: 3, the HN
        checkAll(s"after $opcode: TgtID" -> (get(dut.io.out.tx.dat.bits.tgtID), sn),
          s"after $opcode: SrcID" -> (get(dut.io.out.tx.dat.bits.srcID), rn))
        set(dat.valid, false)
      }
    }
  }
}
