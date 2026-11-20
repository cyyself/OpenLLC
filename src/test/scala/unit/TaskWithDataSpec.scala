package openLLC.unittest

import openLLC._
import CHICode._

/** CCID and HomeNID of the data flits built by TaskWithData.toCHIDATBundle */
class TaskWithDataSpec extends UnitSpec with MemPathTest {

  // CCID is Addr[5:4] of the request, in every data packet: it says which 16 bytes the RN asked for (CHI E.b 2.10.6).
  //
  // Why the code before the fix is wrong: the flit starts as all zeros, and ccID was never set:
  //   val dat = WireInit(0.U.asTypeOf(new CHIDAT()))
  //
  //      offset   0x00   0x10   0x20   0x30
  //             +------+------+------+------+
  //     line X  |      |wanted|      |      |
  //             +------+------+------+------+
  //        CCID    0      1      2      3
  //
  //   RN                                  HN
  //    |------- ReadUnique X + 0x10 ------>|
  //    |<------ CompData X, CCID = 0 ------|   <== BUG: must be 1
  "CompData" should "carry the CCID of the request and the HomeNID" in {
    simulate(new openLLC.TXDAT) { dut =>
      for (off <- Seq(0x00, 0x10, 0x20, 0x30)) {
        restart(dut, dut.io)
        set(dut.io.dat.ready, true)
        val t = dut.io.task
        set(t.valid, true)
        set(t.bits.task.chiOpcode, Dat.CompData)
        set(t.bits.task.off, off)
        set(t.bits.task.homeNID, hn)
        var beats = 0
        for (_ <- 0 until 10) {
          if (isSet(dut.io.dat.valid)) {
            // before the fix: CCID = 0 for every offset
            checkAll(f"CCID (request offset 0x$off%x)" -> (get(dut.io.dat.bits.ccID), off >> 4),
              "HomeNID" -> (get(dut.io.dat.bits.homeNID), hn))
            beats += 1
          }
          val fire = isSet(t.valid) && isSet(t.ready)
          dut.clock.step()
          if (fire) set(t.valid, false)
        }
        check("data beats", beats, 2)
      }
    }
  }

  // HomeNID must be 0 in every Data message other than CompData and DataSepResp (CHI E.b 2.5.5).
  //
  // Why the code before the fix is wrong: it was set whatever the opcode:
  //   dat.homeNID := task.homeNID
  //
  //   HN (3)                                  SN (9)
  //      |----------- WriteNoSnpFull B --------->|
  //      |<------------ CompDBIDResp ------------|
  //      |--- NonCopyBackWrData B, HomeNID = 3 ->|   <== BUG: must be 0
  "NonCopyBackWrData" should "carry HomeNID = 0 and CCID = 0" in {
    simulate(new MemPathTop) { dut =>
      writeBack(dut, splitResp = false) { dat =>
        // before the fix: HomeNID = 3. CCID was right, as it was always 0; it must not become that of the RN's request,
        // whose offset is 0x20, because the WriteNoSnpFull is line-aligned.
        checkAll("HomeNID" -> (get(dat.homeNID), 0), "CCID" -> (get(dat.ccID), 0))
      }
    }
  }
}
