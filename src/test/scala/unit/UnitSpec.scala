package openLLC.unittest

import chisel3._
import chisel3.reflect.DataMirror
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config._
import org.scalatest.flatspec.AnyFlatSpec
import coupledL2.{L2Param, L2ParamKey}
import coupledL2.tl2chi._
import openLLC._
import utility._

/** Base of the module tests: simulates one OpenLLC module on its own (`make unit-test`, needs Verilator).
  *
  * Geometry: 3 RNs, 1 bank, 8 LLC sets, 8 snoop-filter sets, 16-entry buffers, CHI Issue E.b.
  */
abstract class UnitSpec extends AnyFlatSpec with ChiselSim {

  implicit val p: Parameters = new Config((_, _, _) => {
    case CHIIssue => Issue.Eb
    case L2ParamKey => L2Param()
    case LogUtilsOptionsKey => LogUtilsOptions(false, false, true)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.withName("VERBOSE"), 0)
    case CHIAddrWidthKey => 48
    case OpenLLCParamKey => OpenLLCParam(
      ways = 2, sets = 8, banks = 1,
      mshrs = ResourceConfig(16, 16, 16, 16),
      clientCaches = Seq.fill(3)(L2Param(ways = 2, sets = 8)),
      fullAddressBits = 48, FPGAPlatform = true, enablePerf = false, elaboratedTopDown = false, hartIds = Nil
    )
  })

  def set(port: UInt, value: BigInt): Unit = port match {
    case b: Bool => b.poke((value != 0).B)
    case u => u.poke(value.U)
  }
  def set(port: Bool, value: Boolean): Unit = port.poke(value.B)
  def get(port: UInt): BigInt = port.peek().litValue
  def isSet(port: Bool): Boolean = port.peek().litToBoolean

  /** Drive every input in `data` to 0 */
  def clear(data: Data): Unit = data match {
    case r: Record => r.elements.values.foreach(clear)
    case v: Vec[_] => v.foreach(clear)
    case u: UInt if DataMirror.directionOf(u) == ActualDirection.Input && u.getWidth > 0 => set(u, 0)
    case _ =>
  }

  /** Reset the module with all inputs 0 */
  def restart(dut: Module, io: Data): Unit = {
    clear(io)
    val reset = dut.reset.asInstanceOf[Bool]
    reset.poke(true.B)
    dut.clock.step(3)
    reset.poke(false.B)
  }

  def check(what: String, got: BigInt, expected: BigInt): Unit = checkAll(what -> (got, expected))

  /** Check several values, each given as name -> (got, expected), and report all that are wrong */
  def checkAll(values: (String, (BigInt, BigInt))*): Unit = {
    val wrong = values.collect { case (what, (got, expected)) if got != expected =>
      s"$what: got 0x${got.toString(16)}, expected 0x${expected.toString(16)}"
    }
    if (wrong.nonEmpty) fail(wrong.mkString("; "))
  }
}

/** CHI E.b encodings used by the tests */
object CHICode {
  object Req {
    val LCrdReturn = 0x00; val ReadNoSnp = 0x04; val ReadUnique = 0x07; val CleanShared = 0x08; val CleanInvalid = 0x09
    val MakeInvalid = 0x0A; val MakeUnique = 0x0C; val WriteCleanFull = 0x17; val WriteBackFull = 0x1B
    val WriteNoSnpFull = 0x1D; val WriteEvictOrEvict = 0x42
  }
  object Rsp {
    val CompAck = 0x2; val Comp = 0x4; val CompDBIDResp = 0x5; val DBIDResp = 0x6; val ReadReceipt = 0x8
  }
  object Dat {
    val SnpRespData = 0x1; val CopyBackWrData = 0x2; val NonCopyBackWrData = 0x3; val CompData = 0x4
    val WriteDataCancel = 0x7; val NCBWrDataCompAck = 0xC
  }
  object Snp { val SnpUnique = 0x07 }
  object Resp { val I = 0; val UC = 2; val UD_PD = 6 }
}
