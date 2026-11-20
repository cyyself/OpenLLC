package openLLC.unittest

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import coupledL2.tl2chi._
import openLLC._
import CHICode._

/** MemUnit and the downstream TXREQ and TXDAT, connected as in Slice */
class MemPathTop(implicit p: Parameters) extends LLCModule {
  val mem = Module(new MemUnit())
  val txreq = Module(new openLLC.TXREQ())
  val txdat = Module(new openLLC.TXDAT())
  val io = IO(new Bundle {
    val alloc = chiselTypeOf(mem.io.fromMainPipe.alloc_s6)
    val snRxrsp = chiselTypeOf(mem.io.snRxrsp)
    val req = DecoupledIO(new CHIREQ())
    val dat = DecoupledIO(new CHIDAT())
    val busy = Output(Bool())
  })
  mem.io := DontCare
  Seq(mem.io.fromMainPipe.alloc_s4.valid, mem.io.urgentRead.valid, mem.io.rnRxdat.valid, mem.io.rnRxrsp.valid)
    .foreach(_ := false.B)
  mem.io.respInfo.foreach(_.valid := false.B)
  mem.io.fromMainPipe.alloc_s6 <> io.alloc
  mem.io.snRxrsp <> io.snRxrsp
  txreq.io.task <> mem.io.txreq
  txdat.io.task <> mem.io.txdat
  io.req <> txreq.io.req
  io.dat <> txdat.io.dat
  io.busy := mem.io.memInfo.map(_.valid).reduce(_ || _)
}

/** Plays MainPipe, which writes back a dirty victim, and the SN */
trait MemPathTest { this: UnitSpec =>
  val (hn, rn, sn, dbID) = (3, 1, 9, 7)

  /** `beat` is called for each of the two NonCopyBackWrData beats */
  def writeBack(dut: MemPathTop, splitResp: Boolean)(beat: CHIDAT => Unit): Unit = {
    restart(dut, dut.io)
    set(dut.io.req.ready, true)
    set(dut.io.dat.ready, true)
    // the task is that of the refill that displaced the victim: an RN's SrcID, its write data's Resp and offset
    val a = dut.io.alloc
    set(a.valid, true)
    set(a.bits.state.w_datRsp, true)
    set(a.bits.task.chiOpcode, Req.WriteNoSnpFull)
    set(a.bits.task.reqID, 0x31)
    set(a.bits.task.txnID, 0x31)
    set(a.bits.task.srcID, rn)
    set(a.bits.task.tgtID, hn)
    set(a.bits.task.homeNID, hn)
    set(a.bits.task.resp, Resp.UD_PD)
    set(a.bits.task.off, 0x20)
    dut.clock.step()
    set(a.valid, false)

    def rsp(opcode: Int): Unit = {
      val r = dut.io.snRxrsp
      set(r.valid, true)
      set(r.bits.opcode, opcode)
      set(r.bits.txnID, 0x31)
      set(r.bits.dbID, dbID)
      set(r.bits.srcID, sn)
      dut.clock.step()
      set(r.valid, false)
    }
    for (_ <- 0 until 10 if !isSet(dut.io.req.valid)) dut.clock.step()
    assert(isSet(dut.io.req.valid), "no WriteNoSnpFull")
    dut.clock.step(2)
    rsp(if (splitResp) Rsp.DBIDResp else Rsp.CompDBIDResp)
    var dataIDs = Seq.empty[BigInt]
    for (_ <- 0 until 10) {
      if (isSet(dut.io.dat.valid)) {
        check("opcode", get(dut.io.dat.bits.opcode), Dat.NonCopyBackWrData)
        check("TxnID (the DBID)", get(dut.io.dat.bits.txnID), dbID)
        beat(dut.io.dat.bits)
        dataIDs = dataIDs :+ get(dut.io.dat.bits.dataID)
      }
      dut.clock.step()
    }
    assert(dataIDs.sorted == Seq(0, 2).map(BigInt(_)), "DataIDs of the data beats")
    if (splitResp) rsp(Rsp.Comp)
    dut.clock.step(2)
    assert(!isSet(dut.io.busy), "the MemUnit entry was not freed")
  }
}

/** Write data sent to the SN: Resp = 0 (CHI E.b Table 4-27), SrcID = the HN, TgtID = the node that sent the DBID
  * (2.6.3, Table 3-1). MMIOMerger sets the SrcID (MMIOMergerSpec).
  *
  * Why the code before the fix is wrong: it sent the fields of the task that caused the write, and changed only the
  * opcode (and the TxnID, to the DBID):
  * {{{
  *   in.bits.task := e.task
  *   txdat.bits.task.chiOpcode := NonCopyBackWrData
  * }}}
  * Here RN1 writes back A, which displaces the dirty line B from the LLC. B was sent with the fields of A:
  * {{{
  *    RN1 (1)                               HN (3)                            SN (9)
  *       |---------- WriteBackFull A --------->|                                 |
  *       |<----------- CompDBIDResp -----------|                                 |
  *       |--- CopyBackWrData A, Resp = UD_PD ->|                                 |
  *       |                                     * A displaces B, which is dirty   |
  *       |                                     |-------- WriteNoSnpFull B ------>|
  *       |                                     |<---- CompDBIDResp, DBID = 7 ----|
  *       |                                     |------ NonCopyBackWrData B ----->|   <== BUG: Resp = UD_PD, must be 0
  *       |                                     |                                 |            SrcID = 1, must be 3 (HN)
  *       |                                     |                                 |            TgtID = 3, must be 9 (SN)
  * }}}
  */
class MemUnitSpec extends UnitSpec with MemPathTest {
  "MemUnit" should "set Resp, SrcID and TgtID of NonCopyBackWrData" in {
    simulate(new MemPathTop) { dut =>
      for (splitResp <- Seq(false, true)) writeBack(dut, splitResp) { dat =>
        // before the fix: Resp = 6 (UD_PD), TgtID = 3
        checkAll("Resp" -> (get(dat.resp), 0), "TgtID" -> (get(dat.tgtID), sn))
      }
    }
  }
}
