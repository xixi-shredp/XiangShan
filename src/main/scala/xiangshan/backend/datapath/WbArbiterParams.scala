package xiangshan.backend.datapath

import org.chipsalliance.cde.config.Parameters
import chisel3.Output
import chisel3.util.{DecoupledIO, MixedVec, ValidIO, log2Up}
import xiangshan.backend.BackendParams
import xiangshan.backend.Bundles._
import xiangshan.backend.datapath.DataConfig._
import xiangshan.backend.datapath.WbConfig._
import xiangshan.backend.regfile.PregParams

case class WbArbiterParams(
  wbCfgs    : Seq[PregWB],
  pregParams: PregParams,
  backendParams: BackendParams,
) {

  def numIn = wbCfgs.length

  // Register-file identity exists even when this file has no write ports.
  def numOut = pregParams.numWrite.getOrElse(backendParams.getWbPortIndices(pregParams.dataCfg).size)

  def dataWidth = pregParams.dataCfg.dataWidth

  def addrWidth = log2Up(pregParams.numEntries)

  def genInput(implicit p: Parameters) = {
    MixedVec(wbCfgs.map(x => DecoupledIO(new WriteBackBundle(x, backendParams))))
  }

  def genNewInput(implicit p: Parameters) = {
    MixedVec(wbCfgs.map(x => DecoupledIO(new WriteBackRFBundle(x, backendParams))))
  }

  def genOutput(implicit p: Parameters): MixedVec[ValidIO[WriteBackBundle]] = {
    Output(MixedVec(Seq.tabulate(numOut) {
      x =>
        ValidIO(new WriteBackBundle(
          wbCfgs.head.dataCfg match {
            case IntData() => IntWB(port = x)
            case FpData()  => FpWB(port = x)
            case VecData() => VfWB(port = x)
            case V0Data()  => V0WB(port = x)
            case VlData()  => VlWB(port = x)
            case _ => ???
          },
          backendParams
        )
        )
    }
    )
    )
  }

  def genNewOutput(implicit p: Parameters): MixedVec[ValidIO[WriteBackRFBundle]] = {
    Output(MixedVec(Seq.tabulate(numOut) { x =>
      ValidIO(new WriteBackRFBundle(
        wbCfgs.head.dataCfg match {
          case IntData() => IntWB(port = x)
          case FpData()  => FpWB(port = x)
          case VecData() => VfWB(port = x)
          case V0Data()  => V0WB(port = x)
          case VlData()  => VlWB(port = x)
          case _ => ???
        },
        backendParams
      ))
    }))
  }
}
