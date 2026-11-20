package openLLC.unittest

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import coupledL2.tl2chi._
import openLLC._
import CHICode._

/** SNLinkMonitor and the SN's end of the CHI link */
class SNLinkTop(implicit p: Parameters) extends LLCModule {
  val io = IO(new Bundle {
    val hn = Flipped(new DecoupledNoSnpPortIO())
    val snReq = Decoupled(new CHIREQ())
    val snDat = Decoupled(new CHIDAT())
    val nodeID = Input(UInt(NODEID_WIDTH.W))
  })
  val monitor = Module(new SNLinkMonitor())
  monitor.io.in <> io.hn
  monitor.io.nodeID := io.nodeID

  val link = monitor.io.out
  def state(l: Bundle with HasLinkSwitch): LinkState = {
    val s = Wire(new LinkState)
    s.state := MuxLookup(Cat(l.linkactivereq, l.linkactiveack), LinkStates.STOP)(Seq(
      "b10".U -> LinkStates.ACTIVATE, "b11".U -> LinkStates.RUN, "b01".U -> LinkStates.DEACTIVATE))
    s
  }
  def idle[T <: Data](gen: T) = { val w = Wire(Decoupled(gen)); w.valid := false.B; w.bits := 0.U.asTypeOf(gen); w }
  val reqDeact, datDeact = Wire(Bool())
  LCredit2Decoupled(link.tx.req, io.snReq, state(link.tx), reqDeact, Some("snreq"))
  LCredit2Decoupled(link.tx.dat, io.snDat, state(link.tx), datDeact, Some("sndat"))
  Decoupled2LCredit(idle(new CHIRSP()), link.rx.rsp, state(link.rx), Some("snrsp"))
  Decoupled2LCredit(idle(new CHIDAT()), link.rx.dat, state(link.rx), Some("snrdat"))
  link.tx.linkactiveack := RegNext(link.tx.linkactivereq, false.B) || !(reqDeact && datDeact)
  link.rx.linkactivereq := !reset.asBool
  link.rxsactive := true.B
}

/** The SN sends the CompData of a ReadNoSnp to node ReturnNID, with TxnID = ReturnTxnID (CHI E.b 2.5.3, 2.5.4).
  *
  * Why the code before the fix is wrong: only the SrcID was set, so both return fields stayed 0:
  * {{{
  *   Decoupled2LCredit(setSrcID(io.in.tx.req, ...), io.out.tx.req, ...)
  * }}}
  * A cache read:
  * {{{
  *   HN (3)                                                SN (5)                    node 0
  *      |--- ReadNoSnp 0x25, ReturnNID = 0, ReturnTxnID = 0 ->|                         |   <== BUG: must be 3, 0x25
  *      |                                                     |-- CompData, TxnID = 0 ->|
  *      * waits for ever for TxnID 0x25                       |                         |
  * }}}
  *
  * An MMIO read, where the data must go back to the RN that sent it:
  * {{{
  *    RN1 (1)                 HN (3)                                                SN (5)            node 0
  *       |--- ReadNoSnp 0x812 -->|                                                     |                 |
  *       |                       |-- ReadNoSnp 0x812, ReturnNID = 0, ReturnTxnID = 0 ->|                 |   <== BUG
  *       |                       |                                                     |---- CompData -->|
  *       * waits for ever        |                                                     |                 |
  * }}}
  */
class SNLinkMonitorSpec extends UnitSpec {
  private val (hn, sn, rn) = (3, 5, 1)

  /** Returns (ReturnNID, ReturnTxnID) as the SN receives them */
  private def send(dut: SNLinkTop, txnID: Int, srcID: Int): (BigInt, BigInt) = {
    restart(dut, dut.io)
    set(dut.io.nodeID, hn)
    set(dut.io.snReq.ready, true)
    val req = dut.io.hn.tx.req
    set(req.valid, true)
    set(req.bits.opcode, Req.ReadNoSnp)
    set(req.bits.txnID, txnID)
    set(req.bits.srcID, srcID)
    set(req.bits.tgtID, sn)
    var sent = false
    for (_ <- 0 until 200) {
      if (isSet(dut.io.snReq.valid)) {
        check("TxnID at the SN", get(dut.io.snReq.bits.txnID), txnID)
        return (get(dut.io.snReq.bits.returnNID), get(dut.io.snReq.bits.returnTxnID))
      }
      val fire = !sent && isSet(req.ready)
      dut.clock.step()
      if (fire) { sent = true; set(req.valid, false) }
    }
    fail("the request did not reach the SN")
  }

  "SNLinkMonitor" should "set ReturnNID and ReturnTxnID in ReadNoSnp to the SN" in {
    simulate(new SNLinkTop) { dut =>
      // before the fix, ReturnNID and ReturnTxnID were 0 in both requests
      val (nid, txn) = send(dut, txnID = 0x25, srcID = 0)
      checkAll("cache read: ReturnNID (the HN)" -> (nid, hn), "cache read: ReturnTxnID" -> (txn, 0x25))
      // TxnID bit 11: an MMIO read, forwarded for an RN, which sends both fields as 0
      val (mmioNid, mmioTxn) = send(dut, txnID = 0x812, srcID = rn)
      checkAll("MMIO read: ReturnNID (the RN)" -> (mmioNid, rn), "MMIO read: ReturnTxnID" -> (mmioTxn, 0x812))
    }
  }
}
