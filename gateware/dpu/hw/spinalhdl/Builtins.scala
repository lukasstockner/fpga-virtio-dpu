
package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class BUFG() extends BlackBox {
  val io = new Bundle {
    val I = in port Bool()
    val O = out port Bool()
  }
  noIoPrefix()
}

case class IBUF() extends BlackBox {
  val io = new Bundle {
    val I = in port Bool()
    val O = out port Bool()
  }
  ClockDomainTag(this.clockDomain)(io.O)
  noIoPrefix()
}

case class IBUFDS_GTE4(hrow_ck_sel: Int, icntl_rx: Int) extends BlackBox {
  val io = new Bundle {
    val I = in port Bool()
    val IB = in port Bool()
    val CEB = in port Bool()
    val O = out port Bool()
    val ODIV2 = out port Bool()
  }
  addGeneric("REFCLK_EN_TX_PATH", 0)
  addGeneric("REFCLK_HROW_CK_SEL", hrow_ck_sel)
  addGeneric("REFCLK_ICNTL_RX", icntl_rx)
  noIoPrefix()
}
