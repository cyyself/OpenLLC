package openLLC.unittest

import openLLC._
import CHICode._

/** The requester of a CleanInvalid or MakeInvalid gives up the line before it sends the request (CHI E.b 4.7.2), so no
  * RN holds the line afterwards.
  *
  * Why the code before the fix is wrong: the new snoop-filter state, with all bits cleared, was written only when some
  * other RN held the line:
  * {{{
  *   invalidReq_s3 && peerRNs_hit_s3
  * }}}
  * Here RN0 is the only holder of X:
  * {{{
  *    RN0                               HN                                RN1
  *     * drops X                         |                                 |
  *     |--------- CleanInvalid X ------->|                                 |
  *     |                                 * <== BUG: RN0 stays in the SF    |
  *     |<------------- Comp -------------|                                 |
  *     |                                 |<----- ReadNotSharedDirty X -----|
  *     |<----- SnpNotSharedDirty X ------|                                 |   <== needless
  *     |----------- SnpResp_I ---------->|                                 |
  *     |                                 |--------- CompData_SC X -------->|   <== UC was possible
  * }}}
  *
  * The data stays correct, so this is a performance bug.
  */
class MainPipeSpec extends UnitSpec {
  private val requester = 0

  /** Send a CMO for a line held by `holders`; returns the holders after it */
  private def holdersAfter(dut: MainPipe, opcode: Int, holders: Set[Int]): Set[Int] = {
    restart(dut, dut.io)
    val task = dut.io.taskFromArb_s2
    set(task.valid, true)
    set(task.bits.chiOpcode, opcode)
    set(task.bits.srcID, requester)
    dut.clock.step()
    set(task.valid, false)
    val dir = dut.io.dirResp_s3.clients
    set(dir.hit, holders.nonEmpty)
    for (i <- 0 until 3) set(dir.meta(i).valid, holders(i))
    val write = dut.io.dirWReq_s3.clientMetaWReq
    if (isSet(write.valid)) (0 until 3).filter(i => isSet(write.bits.wmeta(i).valid)).toSet else holders
  }

  for ((name, opcode) <- Seq("CleanInvalid" -> Req.CleanInvalid, "MakeInvalid" -> Req.MakeInvalid)) {
    "MainPipe" should s"clear the requester's snoop-filter bit on $name" in {
      simulate(new MainPipe) { dut =>
        for (holders <- Seq(Set(1), Set(requester, 1), Set.empty[Int])) // controls
          assert(holdersAfter(dut, opcode, holders).isEmpty, s"RNs in the snoop filter after $name; before: $holders")
        // before the fix: Set(0), the requester
        assert(holdersAfter(dut, opcode, Set(requester)).isEmpty, s"RNs in the snoop filter after $name from the only holder")
      }
    }
  }
}
