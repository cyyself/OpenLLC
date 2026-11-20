package openLLC.unittest

import chisel3._
import org.chipsalliance.cde.config.Parameters
import coupledL2.tl2chi._
import openLLC._
import CHICode._

/** RNLinkMonitor and the RN's end of the CHI link */
class RNLinkTop(implicit p: Parameters) extends LLCModule {
  val io = IO(new Bundle {
    val rn = Flipped(new DecoupledPortIO())
    val hn = new DecoupledPortIO()
    val entranceID = Input(UInt(NODEID_WIDTH.W))
    val nodeID = Input(UInt(NODEID_WIDTH.W))
  })
  val transmitter = Module(new TransmitterLinkMonitor())
  val monitor = Module(new RNLinkMonitor())
  transmitter.io.in <> io.rn
  monitor.io.out <> transmitter.io.out
  io.hn <> monitor.io.in
  monitor.io.entranceID := io.entranceID
  monitor.io.nodeID := io.nodeID
}

/** The TgtID of a response is the SrcID of the RN's request (CHI E.b Table 3-1).
  *
  * Why the code before the fix is wrong: RNLinkMonitor records the RN's ID, but read it from the raw link flit:
  * {{{
  *   val rnID = RegEnable(rxOut.req.flit.asTypeOf(new CHIREQ()).elements.filter(_._1 == "srcID").head._2,
  *     0.U(NODEID_WIDTH.W), rxOut.req.flitv)
  * }}}
  * The link packs a flit with the first field (QoS) at the LSB, but asTypeOf takes it from the MSB (not to scale):
  * {{{
  *               MSB                                           LSB
  *               +-----------------+-------+-------+-------+-----+
  *   sent:       | ...             | TxnID | SrcID | TgtID | QoS |
  *               +-----+-------+---+---+---+---+---+-------+-----+
  *   read as:    | QoS | TgtID | SrcID | TxnID |             ... |
  *               +-----+-------+-------+-------+-----------------+
  *                             ^^^^^^^^^ <== BUG: these are bits of other fields
  *
  *    RN1 (1)                               HN
  *       |------ ReadUnique, SrcID = 1 ----->|
  *       |                                   *   <== BUG: records 0 as the ID of RN1
  *       |<------ CompData, TgtID = 0 -------|   <== must be 1
  * }}}
  * It also sampled LCrdReturn flits, whose SrcID has no meaning.
  */
class RNLinkMonitorSpec extends UnitSpec {

  private def stepUntil(dut: RNLinkTop, what: String)(cond: => Boolean): Unit = {
    var n = 0
    while (!cond) {
      assert(n < 200, s"timeout: $what")
      dut.clock.step()
      n += 1
    }
  }

  private def sendReq(dut: RNLinkTop, opcode: Int, srcID: Int): Unit = {
    val req = dut.io.rn.tx.req
    set(req.valid, true)
    set(req.bits.opcode, opcode)
    set(req.bits.srcID, srcID)
    set(req.bits.txnID, 0x11)
    set(req.bits.addr, 0x80001000L)
    set(req.bits.size, 6)
    stepUntil(dut, "the link accepts a request")(isSet(req.ready))
    dut.clock.step()
    set(req.valid, false)
  }

  private def test(dut: RNLinkTop, rnID: Int): Unit = {
    restart(dut, dut.io)
    set(dut.io.entranceID, 5)
    set(dut.io.nodeID, 3)
    Seq(dut.io.rn.rx.rsp, dut.io.rn.rx.dat, dut.io.rn.rx.snp, dut.io.hn.tx.req, dut.io.hn.tx.rsp, dut.io.hn.tx.dat)
      .foreach(ch => set(ch.ready, true))
    sendReq(dut, Req.ReadUnique, rnID)
    stepUntil(dut, "the HN receives the request")(isSet(dut.io.hn.tx.req.valid))
    // a credit return, whose SrcID is inapplicable, must not change the recorded ID
    sendReq(dut, Req.LCrdReturn, 7)
    dut.clock.step(10)

    val rsp = dut.io.hn.rx.rsp
    set(rsp.valid, true)
    set(rsp.bits.opcode, Rsp.Comp)
    set(rsp.bits.tgtID, 0x55)
    stepUntil(dut, "the RN receives Comp")(isSet(dut.io.rn.rx.rsp.valid))
    // before the fix: 0 for RN 1
    check(s"RN $rnID: TgtID of Comp", get(dut.io.rn.rx.rsp.bits.tgtID), rnID)
    set(rsp.valid, false)

    val dat = dut.io.hn.rx.dat
    set(dat.valid, true)
    set(dat.bits.opcode, Dat.CompData)
    set(dat.bits.tgtID, 0x55)
    stepUntil(dut, "the RN receives CompData")(isSet(dut.io.rn.rx.dat.valid))
    check(s"RN $rnID: TgtID of CompData", get(dut.io.rn.rx.dat.bits.tgtID), rnID)
  }

  /** A response that leaves in the same cycle as the RN's first request: MMIODiverger's ReadReceipt queue is
    * flow-through, so the ReadReceipt of an ordered MMIO read can do that */
  private def sameCycle(dut: RNLinkTop, rnID: Int): Unit = {
    restart(dut, dut.io)
    set(dut.io.entranceID, 5)
    set(dut.io.nodeID, 3)
    Seq(dut.io.rn.rx.rsp, dut.io.rn.rx.dat, dut.io.rn.rx.snp, dut.io.hn.tx.rsp, dut.io.hn.tx.dat)
      .foreach(ch => set(ch.ready, true))
    set(dut.io.hn.tx.req.ready, false)
    sendReq(dut, Req.ReadNoSnp, rnID)
    stepUntil(dut, "the request is decoded")(isSet(dut.io.hn.tx.req.valid))
    val rsp = dut.io.hn.rx.rsp
    set(rsp.valid, true)
    set(rsp.bits.opcode, Rsp.ReadReceipt)
    set(rsp.bits.tgtID, 0x55)
    stepUntil(dut, "credits for the response")(isSet(rsp.ready))
    set(dut.io.hn.tx.req.ready, true)   // the request and the response are taken on the same clock edge
    dut.clock.step()
    set(dut.io.hn.tx.req.ready, false)
    set(rsp.valid, false)
    stepUntil(dut, "the RN receives the ReadReceipt")(isSet(dut.io.rn.rx.rsp.valid))
    // before the fix: 0, the ID recorded before the request
    check(s"RN $rnID: TgtID of a ReadReceipt sent with the first request", get(dut.io.rn.rx.rsp.bits.tgtID), rnID)
  }

  "RNLinkMonitor" should "take the RN's node ID from the decoded requests" in {
    simulate(new RNLinkTop) { dut =>
      test(dut, rnID = 1)
      test(dut, rnID = 2)
    }
  }

  it should "use the RN's node ID for a response sent with the first request" in {
    simulate(new RNLinkTop) { dut =>
      sameCycle(dut, rnID = 1)
      sameCycle(dut, rnID = 2)
    }
  }
}
