package loopback

import spinal.core._
import spinal.lib._

// GTY Transceiver, generated via Wizard
case class GTY(module: String, rxClk: ClockDomain, txClk: ClockDomain)
    extends BlackBox {
  val io = new Bundle {
    val gtwiz_userclk_tx_active_in = in port Bool()
    val gtwiz_userclk_rx_active_in = in port Bool()

    val gtwiz_reset_clk_freerun_in = in port Bool()
    val gtwiz_reset_all_in = in port Bool()
    val gtwiz_reset_tx_pll_and_datapath_in = in port Bool()
    val gtwiz_reset_tx_datapath_in = in port Bool()
    val gtwiz_reset_rx_pll_and_datapath_in = in port Bool()
    val gtwiz_reset_rx_datapath_in = in port Bool()
    val gtwiz_reset_qpll0lock_in = in port Bool()
    val gtwiz_reset_rx_cdr_stable_out = out port Bool()
    val gtwiz_reset_tx_done_out = out port Bool()
    val gtwiz_reset_rx_done_out = out port Bool()
    val gtwiz_reset_qpll0reset_out = out port Bool()

    val gtpowergood_out = out port Bool()

    val gtytxn_out = out port Bool()
    val gtytxp_out = out port Bool()
    val gtyrxn_in = in port Bool()
    val gtyrxp_in = in port Bool()

    val qpll0clk_in = in port Bool()
    val qpll0refclk_in = in port Bool()
    val qpll1clk_in = in port Bool()
    val qpll1refclk_in = in port Bool()

    val rxdata_out = out port Bits(128 bits)
    val rxdatavalid_out = out port Bits(2 bits)
    val rxheader_out = out port Bits(6 bits)
    val rxheadervalid_out = out port Bits(2 bits)
    val rxstartofseq_out = out port Bits(2 bits)
    val rxgearboxslip_in = in port Bool()
    val rxusrclk_in = in port Bool()
    val rxusrclk2_in = in port Bool()
    val rxoutclk_out = out port Bool()
    val rxpmaresetdone_out = out port Bool()
    val rxprgdivresetdone_out = out port Bool()

    val txdata_in = in port Bits(128 bits)
    val txheader_in = in port Bits(6 bits)
    val txsequence_in = in port Bits(7 bits)
    val txusrclk_in = in port Bool()
    val txusrclk2_in = in port Bool()
    val txoutclk_out = out port Bool()
    val txpmaresetdone_out = out port Bool()
    val txprgdivresetdone_out = out port Bool()
  }

  // Signals that are synchronous to RXUSRCLK2
  ClockDomainTag(rxClk)(
    io.rxdata_out,
    io.rxdatavalid_out,
    io.rxheader_out,
    io.rxheadervalid_out,
    io.rxstartofseq_out,
    io.rxgearboxslip_in,
    io.gtwiz_reset_rx_done_out
  )

  // Signals that are synchronous to TXUSRCLK2
  ClockDomainTag(txClk)(
    io.txdata_in,
    io.txheader_in,
    io.txsequence_in,
    io.gtwiz_reset_tx_done_out
  )

  // Signals that are synchronous to the freerunning clock
  // (which is the main clock domain)
  ClockDomainTag(this.clockDomain)(
    io.gtwiz_reset_rx_cdr_stable_out,
    io.gtwiz_reset_qpll0reset_out
  )

  // Other signals are async

  mapCurrentClockDomain(io.gtwiz_reset_clk_freerun_in, io.gtwiz_reset_all_in)
  noIoPrefix()
  setBlackBoxName(module)
}

// Signals emitted by the GTY IP block to drive the user clock source
case class GTYClockSource() extends Bundle {
  val pma_done = Bool()
  val prgdiv_done = Bool()
  val outclk = Bool()
}

// Generates a user clock from an GTYClockSource
// Technically not an IP block, but written in Verilog for now
case class GTYClockGen() extends BlackBox {
  val io = new Bundle {
    val prgdiv_done = in port Bool()
    val pma_done = in port Bool()
    val outclk = in port Bool()
    val usrclk = out port Bool()
    val active = out port Bool()
  }

  def drive(source: GTYClockSource) {
    this.io.outclk := source.outclk
    this.io.pma_done := source.pma_done
    this.io.prgdiv_done := source.prgdiv_done
  }

  def makeClockDomain(): ClockDomain = {
    val domain = ClockDomain(
      this.io.usrclk,
      !this.io.active,
      config = ClockDomainConfig(resetKind = SYNC)
    )
    ClockDomainTag(domain)(
      this.io.active
    )
    domain
  }

  noIoPrefix()
  setBlackBoxName("gty_clockgen")
}

// Signals produced by a GTY Common QPLL
case class QPLLOutput() extends Bundle {
  val outclk = Bool()
  val outrefclk = Bool()
  val lock = Bool()
}

// Represents a GTY_COMMON block.
// Technically not an IP, but copy-pasted Verilog from the generated example.
case class GTYCommon() extends BlackBox {
  val io = new Bundle {
    val qpll0_refclk = in port Bool()
    val qpll0_reset = in port Bool()
    val qpll0 = out port QPLLOutput()
  }
  noIoPrefix()
  setBlackBoxName("gty_common")
}

case class VIO() extends BlackBox {
  val io = new Bundle {
    val clk = in port Bool()
    val probe_in0 = in port Bits(4 bits)
    val probe_in1 = in port Bits(4 bits)
    val probe_in2 = in port Bits(4 bits)
    val probe_in3 = in port Bits(4 bits)
    val probe_in4 = in port UInt(48 bits)
    val probe_in5 = in port UInt(48 bits)
    val probe_in6 = in port UInt(48 bits)
    val probe_in7 = in port UInt(48 bits)
    val probe_in8 = in port UInt(48 bits)
    val probe_in9 = in port UInt(48 bits)
    val probe_in10 = in port UInt(48 bits)
    val probe_in11 = in port UInt(48 bits)
    val probe_in12 = in port Bits(36 bits)
    val probe_in13 = in port Bits(36 bits)
    val probe_in14 = in port Bits(36 bits)
    val probe_in15 = in port Bits(36 bits)
    val probe_out0 = out port Bool()
    val probe_out1 = out port Bits(4 bits)
    val probe_out2 = out port Bits(4 bits)
    val probe_out3 = out port Bits(4 bits)
    val probe_out4 = out port Bits(4 bits)
  }
  mapCurrentClockDomain(io.clk)
  noIoPrefix()
  setBlackBoxName("vio")
}
