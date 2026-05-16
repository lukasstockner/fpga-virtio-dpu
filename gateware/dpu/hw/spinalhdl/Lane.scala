package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class DiffPair() extends Bundle {
  val p = Bool()
  val n = Bool()
}

case class Block() extends Bundle {
  val header = Bits(2 bits)
  val data = Bits(64 bits)
}

case class Lane(module: String, gtyModule: String, rxClockDomain: ClockDomain, txClockDomain: ClockDomain) extends Component {
  val io = new Bundle {
    // SerDes IO
    val gty_rx = in port DiffPair()
    val gty_tx = out port DiffPair()

    // Reference clock QPLL
    val qpll = in port QPLLOutput()
    // Can ignore when sharing QPLL,
    // as long as the Lane driving it gets reset no later than the others
    val qpll_reset = out port Bool()

    // Clock output
    val rx_clock_source = out port GTYClockSource()
    val tx_clock_source = out port GTYClockSource()

    // TX data bus
    // NOTE: Bit ordering is LSB-first, as in 802.3.
    // Bits 0 and 1 are the header, 2 to 65 are data.
    val tx = slave Stream(Block())

    // RX data bus
    val rx = master Flow(Block())
  }

  val gty = GTY(gtyModule, rxClk = rxClockDomain, txClk = txClockDomain)

  val rx = new ClockingArea(rxClockDomain) {
    val data = gty.io.rxdata_out(0 to 63).reversed
    val header = gty.io.rxheader_out(0 to 1).reversed
    val running = gty.io.gtwiz_reset_rx_done_out

    // Block locking
    val blockLock = BlockLock()
    blockLock.io.running := running
    blockLock.io.header := header
    gty.io.rxgearboxslip_in := blockLock.io.do_slip

    io.rx.payload.data := data
    io.rx.payload.header := header
    io.rx.valid := running && blockLock.io.locked
  }

  val tx = new ClockingArea(txClockDomain) {
    // We don't support TX pauses here
    io.tx.ready := gty.io.gtwiz_reset_tx_done_out
    gty.io.txdata_in := io.tx.payload.data.reversed.resize(128)
    gty.io.txheader_in := io.tx.payload.header.reversed.resize(6)
    gty.io.txsequence_in := 0 // Always low for 64bit datapath
  }

  // GTY SerDes
  io.gty_tx.n := gty.io.gtytxn_out
  io.gty_tx.p := gty.io.gtytxp_out
  gty.io.gtyrxn_in := io.gty_rx.n
  gty.io.gtyrxp_in := io.gty_rx.p

  // GTY reference clock
  gty.io.qpll0clk_in := io.qpll.outclk
  gty.io.qpll0refclk_in := io.qpll.outrefclk
  gty.io.qpll1clk_in := False
  gty.io.qpll1refclk_in := False

  // GTY RX clocking
  gty.io.gtwiz_userclk_rx_active_in := !rxClockDomain.readResetWire
  gty.io.rxusrclk_in := rxClockDomain.readClockWire
  // Internal and user width are both 64bit
  gty.io.rxusrclk2_in := rxClockDomain.readClockWire
  io.rx_clock_source.outclk := gty.io.rxoutclk_out
  io.rx_clock_source.pma_done := gty.io.rxpmaresetdone_out
  io.rx_clock_source.prgdiv_done := gty.io.rxprgdivresetdone_out

  // GTY TX clocking
  gty.io.gtwiz_userclk_tx_active_in := !txClockDomain.readResetWire
  gty.io.txusrclk_in := txClockDomain.readClockWire
  // Internal and user width are both 64bit
  gty.io.txusrclk2_in := txClockDomain.readClockWire
  io.tx_clock_source.outclk := gty.io.txoutclk_out
  io.tx_clock_source.pma_done := gty.io.txpmaresetdone_out
  io.tx_clock_source.prgdiv_done := gty.io.txprgdivresetdone_out

  // GTY Reset stuff
  gty.io.gtwiz_reset_tx_pll_and_datapath_in := False
  gty.io.gtwiz_reset_tx_datapath_in := False
  gty.io.gtwiz_reset_rx_pll_and_datapath_in := False
  gty.io.gtwiz_reset_rx_datapath_in := False
  gty.io.gtwiz_reset_qpll0lock_in := io.qpll.lock
  io.qpll_reset := gty.io.gtwiz_reset_qpll0reset_out

  noIoPrefix()

  this.definitionName = module
}
