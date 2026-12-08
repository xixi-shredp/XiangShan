package adapter

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan._
import xiangshan.backend.vector.Decoder.DecodeChannels

class R25DecodeWidthHarness(implicit p: Parameters) extends Module {
  private val width = p(XSCoreParamsKey).DecodeWidth
  val io = IO(new Bundle {
    val inst = Input(Vec(width, UInt(32.W)))
    val valid = Input(Vec(width, Bool()))
    val accept = Input(Bool())
    val ready = Output(Vec(width, Bool()))
    val outValid = Output(Vec(width, Bool()))
    val outInst = Output(Vec(width, UInt(32.W)))
  })
  val d = Module(new DecodeChannels(width, width, (width, width, width)))
  d.in.redirect := false.B
  d.in.renameCanAccept := io.accept
  for (i <- 0 until width) {
    d.in.mops(i).valid := io.valid(i)
    d.in.mops(i).bits := 0.U.asTypeOf(d.in.mops(i).bits)
    d.in.mops(i).bits.info.rawInst := io.inst(i)
    d.in.mops(i).bits.ctrl.rawInst := io.inst(i)
    d.in.mops(i).bits.info.fromCSR.illegalInst.vsIsOff := true.B
    io.ready(i) := d.in.mops(i).ready
    io.outValid(i) := d.out.uops(i).valid
    io.outInst(i) := d.out.uops(i).bits.ctrl.rawInst
  }
}

class R25DecodeWidthTest extends AnyFlatSpec with ChiselSim {
  private val cfg = new top.FpgaBackendV2NoL3NoRVVConfig(1)
  private val selectedCore = cfg(XSTileKey).head
  implicit val p: Parameters = cfg.alterPartial { case XSCoreParamsKey => selectedCore }
  behavior of "BackendV2 six-lane scalar decode and split buffering"
  it should "preserve six simple instructions and mixed Zacas splits across stalled output boundaries" in {
    simulate(new R25DecodeWidthHarness) { m =>
      val simple = (0 until 36).map(i => (BigInt(0x13) | (BigInt(i + 1) << 20) | (BigInt((i % 30) + 1) << 7), 1))
      val casD = (BigInt(0x5) << 27) | (BigInt(4) << 20) | (BigInt(3) << 15) | (BigInt(3) << 12) | (BigInt(2) << 7) | 0x2f
      val casQ = (BigInt(0x5) << 27) | (BigInt(6) << 20) | (BigInt(3) << 15) | (BigInt(4) << 12) | (BigInt(4) << 7) | 0x2f
      var pending = (simple.take(6) ++ Seq((casD, 2), (casQ, 4)) ++ simple.drop(6) ++ Seq((casQ, 4), (casD, 2))).toVector
      val expected = scala.collection.mutable.Queue.empty[BigInt]
      var accepted = 0
      var observed = 0
      var sixWide = false
      for (i <- 0 until 6) { m.io.valid(i).poke(false.B); m.io.inst(i).poke(0.U) }
      m.io.accept.poke(false.B); m.clock.step(4)
      var cycle = 0
      while ((pending.nonEmpty || expected.nonEmpty || cycle < 20) && cycle < 600) {
        val batch = pending.take(6)
        val accept = cycle % 7 != 2 && cycle % 7 != 3
        m.io.accept.poke(accept.B)
        for (i <- 0 until 6) {
          m.io.valid(i).poke((i < batch.size).B)
          m.io.inst(i).poke((if (i < batch.size) batch(i)._1 else BigInt(0)).U)
        }
        val consumed = batch.indices.filter(i => m.io.ready(i).peek().litToBoolean)
        assert(consumed == (0 until consumed.size), "MOP acceptance must be a prefix")
        consumed.foreach { i =>
          expected ++= Seq.fill(batch(i)._2)(batch(i)._1)
          accepted += batch(i)._2
        }
        pending = pending.drop(consumed.size)
        if (accept) {
          val valid = (0 until 6).filter(i => m.io.outValid(i).peek().litToBoolean)
          sixWide ||= valid.size == 6
          valid.foreach { i =>
            assert(expected.nonEmpty, "Decoder emitted an unaccepted uop")
            assert(m.io.outInst(i).peek().litValue == expected.dequeue(), "Split-uop instruction order changed")
            observed += 1
          }
        }
        m.clock.step(); cycle += 1
      }
      assert(cycle < 600 && pending.isEmpty && expected.isEmpty)
      assert(accepted == 48 && observed == 48 && sixWide)
    }
  }
}
