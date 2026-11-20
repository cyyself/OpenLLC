package openLLC.unittest

import openLLC._
import CHICode._

/** A request may enter MainPipe only if the snoop buffer has room for its snoop.
  *
  * Why the code before the fix is wrong: blockBySnp was computed, but never used:
  * {{{
  *   val blockBySnp = !task_s1.bits.refillTask && (... || (inflight_snoop +& potential_snoop) >= mshrs.snoop.U)
  *   val blockEntrance = blockByMainPipe || blockByRefill || blockByResp || blockByMem // no blockBySnp
  * }}}
  * When the snoop buffer is full:
  * {{{
  *    RN0               RequestArb       MainPipe            SnoopUnit              RN1
  *     |                     |               |                   * 16 of 16 in use   |
  *     |---- ReadUnique X -->|               |                   |                   |
  *     |                     |---- enters -->|                   |                   |   <== BUG: must wait
  *     |                     |               |--- SnpUnique X -->|                   |
  *     |                     |               |                   * <== snoop lost    |
  *     |                     |               |                   |                   |
  *     |                     |               |                   |                   *   never gets the snoop
  *     * waits for ever      |               |                   |                   |
  * }}}
  *
  * A task in s2, s3 or s4 may still need a snoop buffer entry, so it counts as one:
  * {{{
  *   snoops buffered   tasks in s2-s4   next request before   next request now
  *          16               0          enters  <== BUG       waits
  *          14               2          enters  <== BUG       waits
  *          13               3          enters  <== BUG       waits
  *          12               3          enters                enters
  * }}}
  */
class RequestArbSpec extends UnitSpec {

  private def admitted(dut: RequestArb, snoops: Int, pipe: Int, refill: Boolean = false): Boolean = {
    clear(dut.io)
    // buffered snoops, each backed by a refill or a response entry, for other lines
    for (i <- 0 until snoops) {
      val backer = if (i % 2 == 0) dut.io.refillInfo(i / 2) else dut.io.respInfo(i / 2)
      for (e <- Seq(dut.io.snpInfo(i), backer)) {
        set(e.valid, true)
        set(e.bits.reqID, 0x100 + i)
        set(e.bits.tag, 0x700 + i)
      }
    }
    // tasks in s2, s3, s4, in other sets
    for (i <- 0 until pipe) {
      set(dut.io.pipeInfo.valids(i), true)
      set(dut.io.pipeInfo.reqIDs(i), 0x200 + i)
      set(dut.io.pipeInfo.sets(i), 1 + i)
    }
    val task = if (refill) dut.io.refillTask_s1 else dut.io.busTask_s1
    set(task.valid, true)
    set(task.bits.reqID, 0x20)
    set(task.bits.tag, 0x55)
    set(task.bits.chiOpcode, Req.ReadUnique)
    set(task.bits.refillTask, refill)
    set(dut.io.dirRead_s1.ready, true)
    isSet(dut.io.dirRead_s1.valid)
  }

  "RequestArb" should "stop new requests when the snoop buffer may overflow" in {
    simulate(new RequestArb) { dut =>
      restart(dut, dut.io)
      // before the fix, all three requests entered, although their snoop would be the 17th
      assert(!admitted(dut, snoops = 16, pipe = 0), "a request entered with a full snoop buffer")
      assert(!admitted(dut, snoops = 14, pipe = 2), "a request entered with 14 buffered snoops and 2 tasks in s2-s3")
      assert(!admitted(dut, snoops = 13, pipe = 3), "a request entered with 13 buffered snoops and 3 tasks in s2-s4")
      // controls
      assert(admitted(dut, snoops = 12, pipe = 3), "a request was blocked with room in the snoop buffer")
      assert(admitted(dut, snoops = 16, pipe = 0, refill = true), "a refill task, which never snoops, was blocked")
    }
  }

  // Why the code before the fix is wrong: the snoop task starts as all zeros, and its reqID was never set:
  //   val snp_task_s4 = WireInit(0.U.asTypeOf(req_s4))
  //   snp_task_s4.txnID := req_s4.reqID
  // blockBySnp compares the reqID of a new request with those of the buffered snoops. With 0 in every snoop, any
  // buffered snoop would block all requests with reqID 0, and not the requests it should block:
  //
  //   RequestArb                         MainPipe                          SnoopUnit
  //        |--- ReadUnique X, reqID = 0x31 ->|                                 |
  //        |                                 |----- SnpUnique X, reqID = 0 --->|   <== BUG: must be 0x31
  //        |<----------- snpInfo: a snoop with reqID 0 is buffered ------------|
  "MainPipe" should "give a snoop the reqID of its request" in {
    simulate(new MainPipe) { dut =>
      restart(dut, dut.io)
      val task = dut.io.taskFromArb_s2
      set(task.valid, true)
      set(task.bits.chiOpcode, Req.ReadUnique)
      set(task.bits.srcID, 0)
      set(task.bits.reqID, 0x31)
      dut.clock.step()
      set(task.valid, false)
      // s3: RN1 holds the line
      set(dut.io.dirResp_s3.clients.hit, true)
      set(dut.io.dirResp_s3.clients.meta(1).valid, true)
      dut.clock.step()
      assert(isSet(dut.io.snoopTask_s4.valid), "RN1 was not snooped")
      // before the fix: 0
      check("reqID of the snoop", get(dut.io.snoopTask_s4.bits.reqID), 0x31)
    }
  }
}
