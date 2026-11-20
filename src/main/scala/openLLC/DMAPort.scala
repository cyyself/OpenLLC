/** *************************************************************************************
 * Coherent DMA port for OpenLLC: an AXI4 slave that is an internal requester of the HN.
 *
 * OpenLLC only accepts the RN-F request opcodes (ReadNotSharedDirty, ReadUnique,
 * MakeUnique, WriteBackFull, Evict, ...), not the RN-I/RN-D ones (ReadOnce, WriteUnique),
 * so the port is an RN-F that holds a line only for the duration of one access:
 *
 *   read          ReadNotSharedDirty -> CompData -> CompAck -> Evict (WriteBackFull if
 *                 the line came with dirty ownership, UD_PD)
 *   write, full   MakeUnique -> Comp -> CompAck -> WriteBackFull with the AXI data
 *   write, partial ReadUnique -> CompData (merged under WSTRB) -> CompAck -> WriteBackFull
 *
 * Snoops for a line the port holds are answered from its buffer (SnpRespData I_PD when
 * dirty, then the pending WriteBackFull sends CopyBackWrData with Resp=I, which OpenLLC
 * treats as a cancelled write-back), so DMA is coherent with every cached RN.
 *
 * The port is node `numRNs - 1` (the last client of the snoop filter); it connects to
 * the RN crossbar directly, without a CHI link layer.
 *
 * AXI4 side: INCR, FIXED and WRAP bursts of any legal length and size (an INCR burst may
 * cross lines; a WRAP burst is handled as two INCR pieces, from its start to the end of the
 * wrap region and from the start of the region), byte strobes. Up to `entries` lines are in
 * flight (`entries` >= 2; the last free one is kept for whichever of reads and writes has none);
 * an access to a line waits until earlier accesses to it have finished on CHI (not for their
 * R or B). R and B are returned in request order
 * (legal for any IDs). A write's B is sent once every line of it has been written back or
 * its data has been handed to a snooper (the snoop response has been sent).
 *
 * The port is a Normal-memory endpoint: AxCACHE/AxPROT/AxLOCK are ignored (no exclusive
 * monitor: an exclusive access gets OKAY), all accesses are coherent and Non-secure. It
 * expects the home node's behaviour: responses are not retried (RetryAck), CompData is not
 * split (RespSepData/DataSepResp), and a line is not snooped while its CompData or its
 * CopyBackWrData is half transferred. RespErr in a response is reported as SLVERR on R/B.
 * *************************************************************************************
 */

package openLLC

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.amba.axi4.{AXI4Bundle, AXI4BundleParameters, AXI4Parameters}
import coupledL2.tl2chi._
import coupledL2.tl2chi.CHICohStates._

case class DMAPortParams(
  addrBits: Int = 48,
  dataBits: Int = 64,
  idBits: Int = 8,
  entries: Int = 8 // lines in flight
) {
  require(entries >= 2 && addrBits > 6 && idBits > 0 && idBits <= 16, s"DMAPortParams: $this")
  require(dataBits >= 8 && isPow2(dataBits), s"DMAPortParams: dataBits ($dataBits) must be a power of two")
  def axiParams = AXI4BundleParameters(addrBits = addrBits, dataBits = dataBits, idBits = idBits)
}

class DMAEntry(nWords: Int, wordBytes: Int)(implicit p: Parameters) extends LLCBundle {
  val valid = Bool()
  val line = UInt((ADDR_WIDTH - offsetBits).W)
  val isWrite = Bool()
  val lastOfBurst = Bool()     // write: last line of its AXI burst (sends B)
  val id = UInt(16.W)          // write: AXI ID, for B
  val needFill = Bool()        // write: waiting for W beats
  val needReq = Bool()
  val waitData = Bool()        // request sent, CompData / Comp outstanding
  val datMask = UInt(beatSize.W)
  val dataValid = Bool()       // line held (CompData complete, or Comp for MakeUnique)
  val needCompAck = Bool()
  val dbID = UInt(DBID_WIDTH.W)
  val dirty = Bool()
  val denied = Bool()
  val snooped = Bool()         // line handed to a snooper, nothing left to give back
  val needRel = Bool()
  val waitRelRsp = Bool()
  val needRelData = Bool()
  val relBeat = UInt(log2Ceil(beatSize).max(1).W)
  val relDbID = UInt(DBID_WIDTH.W)
  val relDone = Bool()         // CHI side finished
  val respDone = Bool()        // AXI side finished (R beats sent / B accounted)
  val words = Vec(nWords, UInt((8 * wordBytes).W))
  val mask = Vec(nWords, UInt(wordBytes.W))
}

class DMABurst(addrBits: Int, idBits: Int) extends Bundle {
  val id = UInt(idBits.W)
  val addr = UInt(addrBits.W)
  val len = UInt(8.W)
  val size = UInt(3.W)
  val burst = UInt(2.W)
  val lastPiece = Bool() // a WRAP burst is split into two INCR pieces; R LAST / B come with the last one
}

class DMAPort(params: DMAPortParams)(implicit p: Parameters) extends LLCModule with HasCHIOpcodes {
  val io = IO(new Bundle {
    val axi = Flipped(new AXI4Bundle(params.axiParams))
    val chi = new DecoupledPortIO
    val hnID = Input(UInt(NODEID_WIDTH.W))
  })

  private val n = params.entries
  private val idxBits = log2Ceil(n).max(1)
  private val wordBytes = params.dataBits / 8
  private val nWords = blockBytes / wordBytes
  private val wordsPerBeat = beatBytes / wordBytes
  private val aBits = params.addrBits
  require(wordBytes <= beatBytes, s"DMA port: AXI data ($wordBytes B) wider than a CHI beat ($beatBytes B)")
  require(blockBytes == 64 && beatBytes * 8 == DATA_WIDTH, "DMA port: needs 64-byte lines and full-width CHI beats")
  require(aBits <= cacheParams.fullAddressBits && cacheParams.fullAddressBits <= ADDR_WIDTH,
    s"DMA port: AXI address ($aBits bits) wider than the LLC address (${cacheParams.fullAddressBits} bits)")
  // TxnIDs are entry indices; TxnID[11] would mark the request as MMIO
  require(n < (1 << (TXNID_WIDTH - 1)), s"DMA port: too many entries ($n)")
  private val myID = (numRNs - 1).U(NODEID_WIDTH.W)

  val ent = RegInit(VecInit(Seq.fill(n)(0.U.asTypeOf(new DMAEntry(nWords, wordBytes)))))

  def lineOf(a: UInt): UInt = a >> offsetBits
  def wordOf(a: UInt): UInt = if (nWords == 1) 0.U else a(offsetBits - 1, log2Ceil(wordBytes))
  /** Address of beat `k` of an INCR/FIXED burst (WRAP bursts are split into INCR pieces before this is used). */
  def beatAddr(b: DMABurst, k: UInt): UInt = {
    val aligned = (b.addr >> b.size << b.size)(aBits - 1, 0)
    Mux(b.burst === AXI4Parameters.BURST_FIXED || k === 0.U, b.addr, aligned + (k << b.size))(aBits - 1, 0)
  }
  def numLines(b: DMABurst): UInt =
    Mux(b.burst === AXI4Parameters.BURST_FIXED, 1.U, lineOf(beatAddr(b, b.len)) - lineOf(b.addr) + 1.U)
  /**
    * The piece `second` of an AXI burst: INCR and FIXED bursts are one piece. A WRAP burst of T = (len + 1) << size
    * bytes from `addr` in the region [base, base + T) is [addr, base + T) then [base, addr), both INCR; if addr is
    * the start of the region it is one INCR piece.
    */
  def toBurst(a: freechips.rocketchip.amba.axi4.AXI4BundleA, second: Bool): DMABurst = {
    val b = Wire(new DMABurst(aBits, params.idBits))
    b.id := a.id; b.addr := a.addr; b.len := a.len; b.size := a.size; b.burst := a.burst
    b.lastPiece := true.B
    when(a.burst === AXI4Parameters.BURST_WRAP) {
      val beats = a.len +& 1.U                                   // 2, 4, 8 or 16
      val total = (beats << a.size)(12, 0)                        // T bytes
      val base = a.addr & ~((total - 1.U).pad(aBits))
      val firstBeats = (total - (a.addr - base)(12, 0)) >> a.size // beats in [addr, base + T)
      b.burst := AXI4Parameters.BURST_INCR
      b.addr := Mux(second, base, a.addr)
      b.len := Mux(second, beats - firstBeats - 1.U, firstBeats - 1.U)
      b.lastPiece := second || a.addr === base
    }
    b
  }

  /* ---------------- AR / AW: split bursts into per-line entries ---------------- */
  val arQ = Queue(io.axi.ar, 2)
  val awQ = Queue(io.axi.aw, 2)
  val arPiece = RegInit(false.B) // working on the second piece of a WRAP burst
  val awPiece = RegInit(false.B)
  val ar = toBurst(arQ.bits, arPiece)
  val aw = toBurst(awQ.bits, awPiece)
  assert(!arQ.valid || arQ.bits.burst =/= 3.U, "DMAPort: reserved AXI burst type")
  assert(!awQ.valid || awQ.bits.burst =/= 3.U, "DMAPort: reserved AXI burst type")

  val rDescQ = Module(new Queue(new DMABurst(aBits, params.idBits), 4))   // bursts for the R generator
  val wDescQ = Module(new Queue(new DMABurst(aBits, params.idBits), 4))   // bursts for the W filler
  val rChunkQ = Module(new Queue(UInt(idxBits.W), n))                     // read entries, in order
  val wChunkQ = Module(new Queue(UInt(idxBits.W), n))                     // write entries awaiting W
  val bChunkQ = Module(new Queue(UInt(idxBits.W), n))                     // write entries awaiting B

  val arLine = RegInit(0.U(6.W)) // line index within the current AR / AW burst
  val awLine = RegInit(0.U(6.W))
  val arLineAddr = lineOf(ar.addr) + Mux(ar.burst === AXI4Parameters.BURST_FIXED, 0.U, arLine)
  val awLineAddr = lineOf(aw.addr) + Mux(aw.burst === AXI4Parameters.BURST_FIXED, 0.U, awLine)
  val free = VecInit(ent.map(!_.valid))
  val allocIdx = PriorityEncoder(free)

  val sIdle :: sCheck :: sResp :: Nil = Enum(3)
  val snpState = RegInit(sIdle)
  val snpHeld = RegInit(false.B) // the snoop took the data of entry snpIdx
  val snpIdx = Reg(UInt(idxBits.W))
  // entry i's data is still being handed to a snooper (its SnpResp/SnpRespData has not been sent completely).
  // snpHeld/snpIdx are set when the snoop leaves sCheck; in sCheck they still describe the previous snoop.
  def snpHandoff(i: UInt): Bool = snpState === sResp && snpHeld && snpIdx === i
  // An entry whose CHI side is finished (release done, no snoop response with its data still to go) only waits
  // for its R beats or B. It no longer holds the line, so it does not answer snoops or hold back a later access to
  // the line: a manager that holds RREADY until it gets a B for a write to the same line must not deadlock the port.
  def owns(i: Int): Bool = ent(i).valid && !(ent(i).relDone && !snpHandoff(i.U))
  def conflict(l: UInt): Bool = ent.indices.map(i => owns(i) && ent(i).line === l).reduce(_ || _)

  val arCan = arQ.valid && !conflict(arLineAddr) && (arLine =/= 0.U || rDescQ.io.enq.ready) && rChunkQ.io.enq.ready
  val awCan = awQ.valid && !conflict(awLineAddr) && (awLine =/= 0.U || wDescQ.io.enq.ready) &&
    wChunkQ.io.enq.ready && bChunkQ.io.enq.ready
  // A read entry frees only after its R beats are taken and a write entry only after its W beats arrive, so either
  // kind can wait on the manager. The last free entry goes to a read (write) only if a write (read) entry is
  // already in flight: each direction then always has an entry, so entries that wait on the manager (RREADY, or
  // W) cannot fill the port and block the other direction. (A write entry waiting for W still owns its line, so a
  // read of that line waits for the W.)
  val nFree = PopCount(free)
  val anyRd = ent.map(e => e.valid && !e.isWrite).reduce(_ || _)
  val anyWr = ent.map(e => e.valid && e.isWrite).reduce(_ || _)
  val roomR = nFree > 1.U || nFree === 1.U && anyWr
  val roomW = nFree > 1.U || nFree === 1.U && anyRd
  val preferW = RegInit(false.B)
  val doAR = roomR && arCan && (!(roomW && awCan) || !preferW)
  val doAW = roomW && awCan && !doAR
  when(doAR || doAW) { preferW := doAR }

  val arLast = arLine === numLines(ar) - 1.U
  val awLast = awLine === numLines(aw) - 1.U
  rDescQ.io.enq.valid := doAR && arLine === 0.U
  rDescQ.io.enq.bits := ar
  wDescQ.io.enq.valid := doAW && awLine === 0.U
  wDescQ.io.enq.bits := aw
  rChunkQ.io.enq.valid := doAR
  rChunkQ.io.enq.bits := allocIdx
  wChunkQ.io.enq.valid := doAW
  wChunkQ.io.enq.bits := allocIdx
  bChunkQ.io.enq.valid := doAW
  bChunkQ.io.enq.bits := allocIdx
  arQ.ready := doAR && arLast && ar.lastPiece
  awQ.ready := doAW && awLast && aw.lastPiece
  when(doAR) {
    arLine := Mux(arLast, 0.U, arLine + 1.U)
    when(arLast) { arPiece := !ar.lastPiece }
  }
  when(doAW) {
    awLine := Mux(awLast, 0.U, awLine + 1.U)
    when(awLast) { awPiece := !aw.lastPiece }
  }

  when(doAR || doAW) {
    val e = ent(allocIdx)
    e := 0.U.asTypeOf(e)
    e.valid := true.B
    e.isWrite := doAW
    e.line := Mux(doAW, awLineAddr, arLineAddr)
    e.lastOfBurst := doAW && awLast && aw.lastPiece
    e.id := aw.id
    e.needFill := doAW
    e.needReq := doAR
  }

  /* ---------------- W: fill write entries ---------------- */
  val wBeat = RegInit(0.U(8.W))
  val wDesc = wDescQ.io.deq.bits
  val wAddr = beatAddr(wDesc, wBeat)
  val wIdx = wChunkQ.io.deq.bits
  io.axi.w.ready := wDescQ.io.deq.valid && wChunkQ.io.deq.valid
  val wPieceEnd = wBeat === wDesc.len
  val wEndOfLine = wPieceEnd || lineOf(beatAddr(wDesc, wBeat + 1.U)) =/= lineOf(wAddr)
  wDescQ.io.deq.ready := io.axi.w.fire && wPieceEnd
  wChunkQ.io.deq.ready := io.axi.w.fire && wEndOfLine
  when(io.axi.w.fire) {
    val e = ent(wIdx)
    val w = wordOf(wAddr)
    val m = FillInterleaved(8, io.axi.w.bits.strb)
    e.words(w) := (io.axi.w.bits.data & m) | (e.words(w) & ~m)
    e.mask(w) := e.mask(w) | io.axi.w.bits.strb
    wBeat := Mux(wPieceEnd, 0.U, wBeat + 1.U)
    when(wEndOfLine) {
      e.needFill := false.B
      e.needReq := true.B
    }
    assert(io.axi.w.bits.last === (wPieceEnd && wDesc.lastPiece), "DMAPort: WLAST does not match AWLEN")
  }

  /* ---------------- CHI TXREQ ---------------- */
  def mkReq(opcode: UInt, txnID: UInt, line: UInt, expCompAck: Bool): CHIREQ = {
    val r = WireInit(0.U.asTypeOf(new CHIREQ))
    r.tgtID := io.hnID
    r.srcID := myID
    r.txnID := txnID
    r.opcode := opcode
    r.size := log2Ceil(blockBytes).U
    r.addr := line << offsetBits
    r.allowRetry := true.B
    r.order := OrderEncodings.None
    // Evict must have MemAttr ACDE = 0101, i.e. Allocate = 0 (CHI E.b Table 4-7)
    r.memAttr := MemAttr(allocate = opcode =/= Evict, cacheable = true.B, device = false.B, ewa = true.B)
    r.snpAttr := true.B
    r.expCompAck := expCompAck
    r
  }
  def mkRsp(opcode: UInt, txnID: UInt, resp: UInt): CHIRSP = {
    val r = WireInit(0.U.asTypeOf(new CHIRSP))
    r.tgtID := io.hnID
    r.srcID := myID
    r.txnID := txnID
    r.opcode := opcode
    r.resp := resp
    r
  }
  def chiBeat(words: Vec[UInt], i: UInt): UInt =
    VecInit((0 until beatSize).map { j =>
      Cat((0 until wordsPerBeat).reverse.map(k => words(wordsPerBeat * j + k)))
    })(i)
  def mkDat(opcode: UInt, txnID: UInt, resp: UInt, beat: UInt, data: UInt, beValid: Bool): CHIDAT = {
    val d = WireInit(0.U.asTypeOf(new CHIDAT))
    val payload = Mux(beValid, data, 0.U)
    d.tgtID := io.hnID
    d.srcID := myID
    d.txnID := txnID
    // HomeNID must be zero in SnpRespData and CopyBackWrData (CHI E.b 2.5.5)
    d.opcode := opcode
    d.resp := resp
    d.dataID := beat << log2Ceil(beatBytes / 16)
    d.be := Fill(BE_WIDTH, beValid)
    d.data := payload
    d.dataCheck.foreach(_ := VecInit((0 until DATACHECK_WIDTH).map(i => payload(8 * i + 7, 8 * i).xorR ^ true.B)).asUInt)
    d.poison.foreach(_ := 0.U)
    d
  }

  // releases first (they free entries), then new requests
  val reqArb = Module(new Arbiter(new CHIREQ, 2 * n))
  for (i <- 0 until n) {
    val e = ent(i)
    val rel = reqArb.io.in(i)
    rel.valid := e.valid && e.needRel && !e.snooped
    rel.bits := mkReq(Mux(e.dirty, WriteBackFull, Evict), i.U, e.line, false.B)
    when(rel.fire) {
      e.needRel := false.B
      e.waitRelRsp := true.B
    }
    when(e.valid && e.needRel && e.snooped) {
      e.needRel := false.B
      e.relDone := true.B
    }

    val full = e.mask.asUInt.andR
    val rd = reqArb.io.in(n + i)
    rd.valid := e.valid && e.needReq
    rd.bits := mkReq(Mux(e.isWrite, Mux(full, MakeUnique, ReadUnique), ReadNotSharedDirty), i.U, e.line, true.B)
    when(rd.fire) {
      e.needReq := false.B
      e.waitData := true.B
    }
    when(e.valid && e.relDone && e.respDone) { e.valid := false.B }
  }
  io.chi.tx.req <> reqArb.io.out

  /* ---------------- CHI RXDAT: CompData (merged under the write mask) ---------------- */
  io.chi.rx.dat.ready := true.B
  when(io.chi.rx.dat.fire) {
    val dat = io.chi.rx.dat.bits
    val e = ent(dat.txnID(idxBits - 1, 0))
    val beat = dat.dataID >> log2Ceil(beatBytes / 16)
    for (j <- 0 until beatSize; k <- 0 until wordsPerBeat) {
      val w = wordsPerBeat * j + k
      when(beat === j.U) {
        val m = FillInterleaved(8, e.mask(w))
        e.words(w) := (dat.data(8 * wordBytes * (k + 1) - 1, 8 * wordBytes * k) & ~m) | (e.words(w) & m)
      }
    }
    val newMask = e.datMask | UIntToOH(beat, beatSize)
    e.datMask := newMask
    e.dbID := dat.dbID
    e.denied := e.denied || dat.respErr =/= RespErrEncodings.OK
    when(newMask.andR) {
      e.waitData := false.B
      e.dataValid := true.B
      e.needCompAck := true.B
      e.dirty := e.isWrite || dat.resp(2)
    }
    assert(dat.opcode === CompData, "DMAPort: unexpected RXDAT opcode %x", dat.opcode)
    assert(dat.txnID < n.U && e.valid && e.waitData, "DMAPort: CompData for idle txnID %x", dat.txnID)
  }

  /* ---------------- CHI RXRSP: Comp (MakeUnique), Comp / CompDBIDResp (release) ---------------- */
  io.chi.rx.rsp.ready := true.B
  when(io.chi.rx.rsp.fire) {
    val rsp = io.chi.rx.rsp.bits
    val e = ent(rsp.txnID(idxBits - 1, 0))
    when(e.waitData) {
      // Comp for MakeUnique: the line is ours, and the buffer already holds all of it
      e.waitData := false.B
      e.dataValid := true.B
      e.needCompAck := true.B
      e.dirty := true.B
      e.dbID := rsp.dbID
      e.denied := e.denied || rsp.respErr =/= RespErrEncodings.OK
      assert(rsp.opcode === Comp && e.isWrite, "DMAPort: unexpected response %x to MakeUnique", rsp.opcode)
    }.elsewhen(rsp.opcode === CompDBIDResp) {
      e.waitRelRsp := false.B
      e.needRelData := true.B
      e.relBeat := 0.U
      e.relDbID := rsp.dbID
      e.denied := e.denied || rsp.respErr =/= RespErrEncodings.OK
    }.otherwise {
      e.waitRelRsp := false.B
      e.relDone := true.B
      e.denied := e.denied || rsp.respErr =/= RespErrEncodings.OK
    }
    assert(rsp.opcode === CompDBIDResp || rsp.opcode === Comp, "DMAPort: unexpected RXRSP opcode %x", rsp.opcode)
    assert(rsp.txnID < n.U && e.valid && (e.waitData || e.waitRelRsp), "DMAPort: RXRSP for idle txnID %x", rsp.txnID)
  }

  /* ---------------- R: read data, in request order ---------------- */
  val rBeat = RegInit(0.U(8.W))
  val rDesc = rDescQ.io.deq.bits
  val rAddr = beatAddr(rDesc, rBeat)
  val rIdx = rChunkQ.io.deq.bits
  val re = ent(rIdx)
  val rLast = rBeat === rDesc.len
  val rEndOfLine = rLast || lineOf(beatAddr(rDesc, rBeat + 1.U)) =/= lineOf(rAddr)
  io.axi.r.valid := rDescQ.io.deq.valid && rChunkQ.io.deq.valid && re.dataValid
  io.axi.r.bits := DontCare
  io.axi.r.bits.id := rDesc.id
  io.axi.r.bits.data := re.words(wordOf(rAddr))
  io.axi.r.bits.resp := Mux(re.denied, AXI4Parameters.RESP_SLVERR, AXI4Parameters.RESP_OKAY)
  io.axi.r.bits.last := rLast && rDesc.lastPiece
  rDescQ.io.deq.ready := io.axi.r.fire && rLast
  rChunkQ.io.deq.ready := io.axi.r.fire && rEndOfLine
  when(io.axi.r.fire) {
    rBeat := Mux(rLast, 0.U, rBeat + 1.U)
    when(rEndOfLine) { re.respDone := true.B }
  }

  /* ---------------- B: once every line of the burst is done ---------------- */
  val bQ = Module(new Queue(new Bundle {
    val id = UInt(params.idBits.W)
    val err = Bool()
  }, 2))
  val bErr = RegInit(false.B)
  val bIdx = bChunkQ.io.deq.bits
  val be = ent(bIdx)
  val bGo = bChunkQ.io.deq.valid && be.relDone && !snpHandoff(bIdx) && (!be.lastOfBurst || bQ.io.enq.ready)
  bChunkQ.io.deq.ready := bGo
  bQ.io.enq.valid := bGo && be.lastOfBurst
  bQ.io.enq.bits.id := be.id
  bQ.io.enq.bits.err := bErr || be.denied
  when(bGo) {
    be.respDone := true.B
    bErr := Mux(be.lastOfBurst, false.B, bErr || be.denied)
  }
  io.axi.b.valid := bQ.io.deq.valid
  io.axi.b.bits := DontCare
  io.axi.b.bits.id := bQ.io.deq.bits.id
  io.axi.b.bits.resp := Mux(bQ.io.deq.bits.err, AXI4Parameters.RESP_SLVERR, AXI4Parameters.RESP_OKAY)
  bQ.io.deq.ready := io.axi.b.ready

  /* ---------------- snoops, answered from the buffer ---------------- */
  val snp = Reg(new CHISNP)
  val snpWithData = Reg(Bool())
  val snpResp = Reg(UInt(RESP_WIDTH.W))
  val snpBeat = RegInit(0.U(log2Ceil(beatSize).max(1).W))
  val snpWords = Reg(Vec(nWords, UInt((8 * wordBytes).W)))

  io.chi.rx.snp.ready := snpState === sIdle
  when(io.chi.rx.snp.fire) {
    snp := io.chi.rx.snp.bits
    snpState := sCheck
  }
  val snpLine = (snp.addr << 3) >> offsetBits
  val hitVec = VecInit(ent.indices.map(i => owns(i) && ent(i).line === snpLine))
  val hitIdx = PriorityEncoder(hitVec)
  val h = ent(hitIdx)
  val hit = hitVec.asUInt.orR
  assert(!(snpState === sCheck && PopCount(hitVec) > 1.U), "DMAPort: two entries own the snooped line")
  // the home node does not snoop a line between CompDBIDResp and the WriteData (CHI E.b 4.11.2); if it did, wait
  // until all CopyBackWrData has gone, so that every packet of it has the same Resp
  val hBusy = hit && h.needRelData
  val evictSent = h.waitRelRsp && !h.dirty
  val holds = hit && h.dataValid && !h.snooped && !h.relDone && !evictSent
  assert(!(snpState === sCheck && hit && h.waitData && h.datMask =/= 0.U),
    "DMAPort: snoop for a line whose CompData is half received")
  when(snpState === sCheck && !hBusy) {
    val give = holds && snp.opcode =/= SnpMakeInvalid && (h.dirty || snp.retToSrc)
    snpWithData := give
    snpResp := Mux(give && h.dirty, I_PD, I)
    snpWords := h.words
    when(holds) { h.snooped := true.B }
    snpHeld := holds
    snpIdx := hitIdx
    snpBeat := 0.U
    snpState := sResp
  }

  /* ---------------- CHI TXRSP: SnpResp, CompAck ---------------- */
  val rspArb = Module(new Arbiter(new CHIRSP, 1 + n))
  rspArb.io.in(0).valid := snpState === sResp && !snpWithData
  rspArb.io.in(0).bits := mkRsp(SnpResp, snp.txnID, snpResp)
  when(rspArb.io.in(0).fire) { snpState := sIdle }
  for (i <- 0 until n) {
    val e = ent(i)
    val in = rspArb.io.in(1 + i)
    in.valid := e.valid && e.needCompAck
    in.bits := mkRsp(CompAck, e.dbID, 0.U)
    when(in.fire) {
      e.needCompAck := false.B
      when(e.snooped) { e.relDone := true.B }.otherwise { e.needRel := true.B }
    }
  }
  io.chi.tx.rsp <> rspArb.io.out

  /* ---------------- CHI TXDAT: SnpRespData, CopyBackWrData ---------------- */
  val datArb = Module(new Arbiter(new CHIDAT, 1 + n))
  datArb.io.in(0).valid := snpState === sResp && snpWithData
  datArb.io.in(0).bits := mkDat(SnpRespData, snp.txnID, snpResp, snpBeat, chiBeat(snpWords, snpBeat), true.B)
  when(datArb.io.in(0).fire) {
    snpBeat := snpBeat + 1.U
    when(snpBeat === (beatSize - 1).U) { snpState := sIdle }
  }
  for (i <- 0 until n) {
    val e = ent(i)
    val in = datArb.io.in(1 + i)
    in.valid := e.valid && e.needRelData
    in.bits := mkDat(CopyBackWrData, e.relDbID, Mux(e.snooped, I, UD_PD), e.relBeat, chiBeat(e.words, e.relBeat),
      !e.snooped)
    when(in.fire) {
      e.relBeat := e.relBeat + 1.U
      when(e.relBeat === (beatSize - 1).U) {
        e.needRelData := false.B
        e.relDone := true.B
      }
    }
  }
  io.chi.tx.dat <> datArb.io.out
}
