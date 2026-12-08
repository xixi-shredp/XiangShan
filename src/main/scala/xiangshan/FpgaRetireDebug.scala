package xiangshan
import chisel3._
/** Architectural retirement groups, oldest lane first. size counts original instructions,
  * including fusion and CROB compression; PC/instruction identify the first instruction.
  * ordinal is the zero-based ordinal of that first instruction since CPU reset. */
class FpgaRetireDebug(lanes: Int) extends Bundle {
  val commit_valid = UInt(lanes.W)
  val commit_pc = UInt((64 * lanes).W)
  val commit_inst = UInt((32 * lanes).W)
  val commit_is_rvc = UInt(lanes.W)
  val commit_size = UInt((8 * lanes).W)
  val commit_ordinal = UInt((64 * lanes).W)
  val cycle = UInt(64.W)
  val cpu_reset = Bool()
  val critical_error = Bool()
}
