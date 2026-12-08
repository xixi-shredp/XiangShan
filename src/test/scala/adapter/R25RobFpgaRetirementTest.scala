package adapter

import chisel3._
import chisel3.util._
import chisel3.reflect.DataMirror
import chisel3.ActualDirection
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.FpgaBackendV2NoL3NoRVVConfig
import xiangshan._
import xiangshan.backend.BackendParams
import xiangshan.backend.fu.FuType
import xiangshan.backend.rename.CompressType
import xiangshan.backend.rob.Rob

/** The production ROB at BackendV2Config dimensions, with its actual
  * enqueue, redirect, commit gating and FPGA observation. No replacement ROB. */
class R25RobFpgaHarness(implicit p: Parameters) extends LazyModule with HasXSParameter {
  val params = backendParams
  params.allExuParams.zipWithIndex.foreach { case (e, i) =>
    e.bindBackendParam(params); e.updateIQWakeUpConfigs(params.iqWakeUpParams); e.updateExuIdx(i)
  }
  params.allSchdParams.foreach(_.bindBackendParam(params))
  params.allIssueParams.foreach { q => q.bindBackendParam(params); q.exuBlockParams.foreach(_.bindIssueBlockParam(q)) }
  val rob = LazyModule(new Rob(params))
  class R25RobFpgaHarnessImp extends LazyModuleImp(this) {
    val io = IO(new Bundle {
      val admit = Input(Bool()); val pair = Input(Bool())
      val formerCount = Input(UInt(4.W)); val latterCount = Input(UInt(4.W))
      val block = Input(Bool()); val squash = Input(Bool()); val squashFormer = Input(Bool())
      val exception = Input(Bool())
      val accepted = Output(Bool()); val tap = Output(new FpgaRetireDebug(2 * CommitWidth))
    })
    val d = rob.module
    def zeroInputs(data: Data): Unit = data match {
      case a: Aggregate => a.getElements.foreach(zeroInputs)
      case leaf if DataMirror.directionOf(leaf) == ActualDirection.Input => leaf := 0.U.asTypeOf(leaf)
      case _ => ()
    }
    zeroInputs(d.in); zeroInputs(d.out)
    d.out.trace.blockCommit := io.block
    d.in.wfiEnable := false.B
    d.in.vstartIsZero := true.B
    d.in.redirect.valid := io.squash
    d.in.redirect.bits.robIdx.value := 0.U
    d.in.redirect.bits.robIdx.flag := false.B
    d.in.redirect.bits.robIdx.isFormer := io.squashFormer
    d.in.redirect.bits.level := RedirectLevel.flush
    val total = io.formerCount +& Mux(io.pair, io.latterCount, 0.U)
    def encode(n: UInt): UInt = (n * (n +& 3.U)) >> 1
    for (i <- 0 until 2) {
      val u = d.in.enq.req(i).bits
      d.in.enq.req(i).valid := io.admit && (if(i == 0) true.B else io.pair)
      d.in.enq.needAlloc(i) := (i == 0).B && io.admit
      u.robIdx.value := 0.U; u.robIdx.flag := false.B; u.robIdx.isFormer := (i == 0).B
      u.firstUop := (i == 0).B; u.lastUop := true.B
      u.entryPairType := Mux(io.pair, CompressType.CC, CompressType.NORMAL)
      u.interruptSafe := true.B
      u.fuType := FuType.alu.U
      u.fpgaPc.get := (if(i == 0) 0x80001000L else 0x8000100cL).U
      u.fpgaInstr.get := (if(i == 0) 0x00100093L else 0x00200113L).U
      u.fpgaInstrCount.get := (if(i == 0) io.formerCount else io.latterCount)
      u.traceBlockInPipe.iretire := encode(total)
      u.formerTraceIretire := encode(io.formerCount)
      u.hasException := io.exception
      u.exceptionVec(ExceptionNO.illegalInstr) := io.exception
      u.slotNeedFlushMask := Mux(io.exception, 1.U, 0.U)
    }
    io.accepted := io.admit && d.in.enq.canAccept
    io.tap := d.out.fpga_debug.get
  }
  lazy val module = new R25RobFpgaHarnessImp
}

class R25RobFpgaRetirementTest extends AnyFlatSpec with ChiselSim {
  private val cfg = top.ArgParser.parse(Array("--config", "FpgaBackendV2NoL3NoRVVConfig", "--issue", "E.b", "--fpga-platform", "--reset-gen"))._1
  private val selectedCore = cfg(XSTileKey).head
  implicit val p: Parameters = cfg.alterPartial { case XSCoreParamsKey => selectedCore }
  behavior of "production ROB FPGA retirement"
  it should "count fused groups once, suppress blocked and squashed halves, and reset the real ordinal" in {
    utility.ChiselDB.init(false)
    utility.Constantin.init(false)
    simulate(LazyModule(new R25RobFpgaHarness).module) { m =>
      def init(): Unit = {
        m.io.admit.poke(false.B); m.io.pair.poke(true.B)
        m.io.formerCount.poke(3.U); m.io.latterCount.poke(1.U)
        m.io.block.poke(true.B); m.io.squash.poke(false.B); m.io.squashFormer.poke(false.B)
        m.io.exception.poke(false.B)
      }
      def resetDut(): Unit = { init(); m.reset.poke(true.B); m.clock.step(5); m.reset.poke(false.B); m.clock.step(12) }
      def admit(): Unit = {
        m.io.admit.poke(true.B)
        var n=0; while(!m.io.accepted.peek().litToBoolean && n<30){m.clock.step();n+=1}
        assert(n<30); m.clock.step(); m.io.admit.poke(false.B); m.clock.step(8)
      }
      def collect(cycles: Int): Seq[(Int,BigInt,BigInt,BigInt)] = {
        var groups=Vector.empty[(Int,BigInt,BigInt,BigInt)]
        for(_ <- 0 until cycles) {
          val v=m.io.tap.commit_valid.peek().litValue
          val sizes=m.io.tap.commit_size.peek().litValue
          val ord=m.io.tap.commit_ordinal.peek().litValue
          val pc=m.io.tap.commit_pc.peek().litValue
          for(l <- 0 until 16 if v.testBit(l)) groups :+= ((l,(sizes>>(8*l))&255,(ord>>(64*l))&((BigInt(1)<<64)-1),(pc>>(64*l))&((BigInt(1)<<64)-1)))
          m.clock.step()
        }; groups
      }
      resetDut(); admit(); assert(collect(5).isEmpty)
      m.io.block.poke(false.B)
      val full=collect(40)
      assert(full.map(x => (x._1,x._2,x._3)) == Seq((0,BigInt(3),BigInt(0)),(1,BigInt(1),BigInt(3))),full.toString)
      assert(full.head._4 == BigInt("80001000",16)); assert(collect(20).isEmpty)
      // Same physical entry: redirect flushes the latter half, preserving former.
      resetDut(); admit(); m.io.squash.poke(true.B); m.clock.step(); m.io.squash.poke(false.B)
      m.clock.step(20); m.io.block.poke(false.B)
      val partial=collect(50)
      assert(partial.map(x => (x._1,x._2,x._3)) == Seq((0,BigInt(3),BigInt(0))),partial.toString)
      // Precise exception and then flush of the faulting former retires neither half.
      resetDut(); m.io.exception.poke(true.B); admit(); m.io.exception.poke(false.B)
      m.io.block.poke(false.B); assert(collect(8).isEmpty)
      m.io.squashFormer.poke(true.B); m.io.squash.poke(true.B); m.clock.step(); m.io.squash.poke(false.B)
      assert(collect(50).isEmpty)
    }
  }
}
