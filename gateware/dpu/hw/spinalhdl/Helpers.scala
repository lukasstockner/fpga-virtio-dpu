package spinalhdl

import spinal.core._
import spinal.lib._

case class DiffPair() extends Bundle {
  val p = Bool()
  val n = Bool()
}
