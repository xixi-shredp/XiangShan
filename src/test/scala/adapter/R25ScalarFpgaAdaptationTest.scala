package adapter

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.{BackendV2Config, FpgaBackendV2NoL3NoRVVConfig}
import xiangshan._
import xiangshan.backend.vector.Decoder._

/** Uses the actual decoder definition, including scalar atomics sharing the split channel. */
class R25ScalarDecoderHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val inst = Input(UInt(32.W))
    val valid = Input(Bool())
    val ready = Output(Bool())
    val outValid = Output(Bool())
    val illegal = Output(Bool())
    val vectorWrite = Output(Bool())
    val numUops = Output(UInt(4.W))
    val anyException = Output(Bool())
  })
  val d = Module(new DecodeChannels(p(XSCoreParamsKey).DecodeWidth, p(XSCoreParamsKey).RenameWidth, (p(XSCoreParamsKey).DecodeWidth, p(XSCoreParamsKey).DecodeWidth, p(XSCoreParamsKey).DecodeWidth)))
  d.in.redirect := false.B
  d.in.mops.foreach { mop => mop.valid := false.B; mop.bits := 0.U.asTypeOf(mop.bits) }
  d.in.renameCanAccept := true.B
  d.in.mops(0).valid := io.valid
  d.in.mops(0).bits.info.rawInst := io.inst
  d.in.mops(0).bits.ctrl.rawInst := io.inst
  d.in.mops(0).bits.info.fromCSR.illegalInst.vsIsOff := true.B
  io.ready := d.in.mops(0).ready
  io.outValid := d.out.uops(0).valid
  io.illegal := d.out.uops(0).bits.info.exceptionII
  io.vectorWrite := d.out.uops.map(x => x.valid && (x.bits.info.vpWen || x.bits.info.vlWen)).reduce(_ || _)
  io.numUops := PopCount(d.out.uops.map(_.valid))
  io.anyException := d.out.uops.map(x => x.valid && x.bits.info.exceptionII).reduce(_ || _)
}

class R25ScalarFpgaAdaptationTest extends AnyFlatSpec with ChiselSim {
  private val cfg = new FpgaBackendV2NoL3NoRVVConfig(1)
  private val selectedCore = cfg(XSTileKey).head
  implicit val p: Parameters = cfg.alterPartial { case XSCoreParamsKey => selectedCore }
  behavior of "BackendV2Config scalar FPGA adaptation"
  for (hasVPU <- Seq(false, true)) {
    it should s"preserve scalar store queue backpressure with HasVPU=$hasVPU" in {
      simulate(new Module {
        val io = IO(new Bundle {
          val staReady = Input(Bool())
          val stdReady = Input(Bool())
          val vstdReady = Input(Bool())
          val ready = Output(Bool())
        })
        io.ready := xiangshan.backend.StoreDispatchReady(io.staReady, io.stdReady, io.vstdReady, hasVPU)
      }) { m =>
        // A disabled VSTD sink stays not-ready. Scalar STA/STD stalls still propagate;
        // enabling VPU retains the original three-consumer handshake.
        for (sta <- Seq(false, true); std <- Seq(false, true); vstd <- Seq(false, true)) {
          m.io.staReady.poke(sta.B)
          m.io.stdReady.poke(std.B)
          m.io.vstdReady.poke(vstd.B)
          m.clock.step()
          if (!sta || !std) m.io.ready.expect(false.B)
          else if (!hasVPU) m.io.ready.expect(true.B)
          else m.io.ready.expect(vstd.B)
        }
      }
    }
  }
  it should "retain every unmodified scalar BackendV2Config parameter" in {
    val original = new BackendV2Config(1).alterPartial { case DebugOptionsKey => cfg(DebugOptionsKey) }
    val expected = original(XSTileKey).head.copy(HasVPU = false,
      VecLoadPipelineWidth = 0, VecStorePipelineWidth = 0,
      L2CacheParamsOpt = original(XSTileKey).head.L2CacheParamsOpt.map(_.copy(supportSeparateWriteCompletion = true)))
    assert(cfg(XSTileKey).head == expected)
    assert(cfg(system.SoCParamsKey) == original(system.SoCParamsKey).copy(OpenLLCParamsOpt = None, UseCoherentBusTime = true))
    assert(cfg(system.EnableCachelessCHIHome))
    val scalarExus = cfg(XSTileKey).head.backendParams.intSchdParams.get.issueBlockParams.flatMap(_.allExuParams)
    assert(scalarExus.forall(e => !e.readVlRf && !e.readV0Rf), "shared scalar issue queues must not depend on vector register context")
    assert(scalarExus.forall(e => e.vlRD == null && e.v0RD == null))
    val currentRegion = cfg(XSTileKey).head.backendParams.getIntRegionParam
    val originalRegion = original(XSTileKey).head.backendParams.getIntRegionParam
    assert(currentRegion.issueParams.count(_.hasLdu) == originalRegion.issueParams.count(_.hasLdu))
    assert(currentRegion.issueParams.count(_.hasSta) == originalRegion.issueParams.count(_.hasSta))
    import xiangshan.backend.fu.FuConfig
    assert(FuConfig.ScalarLduCfg.copy(readVl = true, readV0 = true, readVType = true) == FuConfig.LduCfg)
    assert(FuConfig.ScalarStaCfg.copy(readVl = true, readV0 = true, readVType = true) == FuConfig.StaCfg)
    assert(cfg(DebugOptionsKey).FPGAPlatform && !cfg(DebugOptionsKey).AlwaysBasicDiff)
    val cp = cfg(XSTileKey).head
    assert(cp.EnableBackendV2Config && !cp.EnableDispatchIQBalanceOpt)
    assert(cp.DecodeWidth == 6 && cp.RenameWidth == 6 && cp.RabCommitWidth == 6)
    assert(cp.RobSize == 208 && cp.RabSize == 256)
    assert(cp.intPreg.numEntries == 224 && cp.intPreg.numBank == 1)
    assert(cp.fpPreg.numEntries == 192 && cp.fpPreg.numBank == 1)
    def shape(c: XSCoreParameters) = c.backendParams.intSchdParams.get.issueBlockParams.map(i =>
      (i.allExuParams.map(_.name), i.numEntries, i.numEnq, i.numComp))
    assert(shape(cp) == shape(original(XSTileKey).head), "V2 scalar IQ topology/dimensions changed")
    assert(scalarExus.filter(_.hasLoadFu).forall(e => !e.writeVecRf && !e.writeV0Rf))
    assert(scalarExus.forall(e => !e.writeVecRf && !e.writeVlRf))

  }
  it should "preserve all Zacas scalar widths aq-rl forms and reject odd AMOCAS-Q register pairs" in {
    simulate(new R25ScalarDecoderHarness) { m =>
      m.io.valid.poke(false.B); m.io.inst.poke(0.U); m.clock.step(3)
      def check(inst: Long, illegal: Boolean, uops: Int): Unit = {
        m.io.inst.poke(inst.U); m.io.valid.poke(true.B)
        var n=0; while(!m.io.outValid.peek().litToBoolean && n<30){m.clock.step();n+=1}
        assert(n<30, f"no result for $inst%08x")
        m.io.anyException.expect(illegal.B); m.io.vectorWrite.expect(false.B)
        m.io.numUops.expect(uops.U)
        m.clock.step(); m.io.valid.poke(false.B); m.clock.step(12)
      }
      for(width <- 0 to 4; aqrl <- 0 to 3) {
        val inst = (0x5L << 27) | (aqrl.toLong << 25) | (4L << 20) | (3L << 15) | (width.toLong << 12) | (2L << 7) | 0x2fL
        check(inst, false, if(width==4) 4 else 2)
      }
      for((rd,rs2) <- Seq((3,4),(2,5),(3,5))) {
        val inst=(0x5L<<27)|(rs2.toLong<<20)|(3L<<15)|(4L<<12)|(rd.toLong<<7)|0x2fL
        check(inst,true,1)
      }
    }
  }
  it should "reject vector arithmetic memory and vset while retaining scalar integer FP atomics and privilege decode" in {
    simulate(new R25ScalarDecoderHarness) { m =>
      m.io.valid.poke(false.B); m.io.inst.poke(0.U); m.clock.step(3)
      // RV64 ADDI, LD, SD, FADD.D, AMOADD.D, AMOCAS.D, FENCE, MRET, SFENCE.VMA.
      val scalar = Seq(0x00100093L, 0x00013083L, 0x00113023L, 0x02000053L,
        0x000130afL, 0x280130afL, 0x0000000fL, 0x30200073L, 0x12000073L)
      // VADD.VV, VLE8.V, VSE8.V, VSETVLI, VSETIVLI, VSETVL.
      val vector = Seq(0x02000057L, 0x02000007L, 0x02000027L,
        0x00007057L, 0xc0007057L, 0x80007057L)
      for ((inst, illegal) <- scalar.map(_ -> false) ++ vector.map(_ -> true)) {
        m.io.inst.poke(inst.U); m.io.valid.poke(true.B)
        var n = 0
        while (!m.io.outValid.peek().litToBoolean && n < 30) { m.clock.step(); n += 1 }
        assert(n < 30, f"no decode result for $inst%08x")
        m.io.illegal.expect(illegal.B)
        m.io.vectorWrite.expect(false.B)
        m.clock.step(); m.io.valid.poke(false.B); m.clock.step(12)
      }
    }
  }
}

/** Actual CROB compressor: a cleared fusion follower must remain in the architectural mask. */
class R25ScalarCompressionHarness(implicit p: Parameters) extends Module {
  private val width = p(XSCoreParamsKey).RenameWidth
  val io = IO(new Bundle {
    val archValid = Input(UInt(width.W)); val actualValid = Input(UInt(width.W)); val simple = Input(UInt(width.W))
    val former = Output(UInt(width.W)); val latter = Output(UInt(width.W))
    val head = Output(UInt(width.W)); val tail = Output(UInt(width.W))
  })
  val c = Module(new xiangshan.backend.rename.CompressUnit)
  c.io.forceNoCompress := false.B
  for(i <- 0 until width) {
    c.io.in(i).valid := io.archValid(i)
    c.io.in(i).bits := 0.U.asTypeOf(c.io.in(i).bits)
    c.io.in(i).bits.firstUop := true.B
    c.io.in(i).bits.lastUop := true.B
    c.io.in(i).bits.simple := io.simple(i)
    c.io.in(i).bits.instr := "h00100093".U
    c.io.in(i).bits.fuType := xiangshan.backend.fu.FuType.alu.U
    c.io.actualValid(i) := io.actualValid(i)
  }
  io.former := c.io.out.formerSlotMask(0)
  io.latter := c.io.out.latterSlotMask(0)
  io.head := c.io.out.isEntryHeadLane.asUInt
  io.tail := c.io.out.isEntryTailLane.asUInt
}

class R25ScalarCompressionAccountingTest extends AnyFlatSpec with ChiselSim {
  private val cfg = top.ArgParser.parse(Array("--config","FpgaBackendV2NoL3NoRVVConfig","--issue","E.b","--fpga-platform","--reset-gen"))._1
  private val selectedCore = cfg(XSTileKey).head
  implicit val p: Parameters = cfg.alterPartial { case XSCoreParamsKey => selectedCore }
  behavior of "actual scalar CROB masks feeding FPGA counts"
  it should "retain the fused architectural follower in a multi-instruction former group" in {
    simulate(new R25ScalarCompressionHarness) { m =>
      m.io.archValid.poke("b00001111".U)
      m.io.actualValid.poke("b00001101".U) // lane 1 is the fused follower suppressed by decode.
      m.io.simple.poke("b00000111".U)
      m.clock.step()
      m.io.former.expect("b00000111".U)
      m.io.latter.expect("b00001000".U)
      assert(m.io.head.peek().litValue.testBit(0))
      assert(m.io.tail.peek().litValue.testBit(3))
    }
  }
}
