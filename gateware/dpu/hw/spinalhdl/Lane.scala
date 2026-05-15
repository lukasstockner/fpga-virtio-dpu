package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class DiffPair() extends Bundle {
  val p = Bool()
  val n = Bool()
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

    // Diagnostic info
    val status_locked_for = out port UInt(48 bits)
    val status_unlocked_for = out port UInt(48 bits)
    val status_lock = out port Bool()
    val status_rx = out port RXStatus()
    val config_idle_pattern = in port Bits(4 bits)
    val status_power_good = out port Bool()

    // TX data bus
    val tx_running = out port Bool()
    val tx_header = in port Bits(64 bits)
    val tx_data = in port Bits(64 bits)

    // RX data bus
    val rx_running = out port Bool()
    val rx_header = out port Bits(2 bits)
    val rx_data = out port Bits(64 bits)
    val rx_block_lock = out port Bool()
  }

  val gty = GTY(gtyModule, rxClk = rxClockDomain, txClk = txClockDomain)

  val rx = new ClockingArea(rxClockDomain) {
    val running = Bool()
    val data = Bits(64 bits)
    val header = Bits(2 bits)
    val blockLocked = Bool()

    // Block locking
    val blockLock = BlockLock()
    blockLock.io.running := running
    blockLock.io.header := header
    blockLocked := blockLock.io.locked

    // EXPERIMENT: Own gearbox
    // val gearbox = Gearbox66x66()
    // gearbox.io.in_data := gty.io.rxheader_out(0 to 1) ## gty.io.rxdata_out(0 to 63)
    // gearbox.io.slip := blockLock.io.do_slip
    // data := gearbox.io.out_data(63 downto 0).reversed
    // header := gearbox.io.out_data(65 downto 64).reversed

    // RX Detector
    val rxDetector = RXDetector()
    rxDetector.io.data := data
    rxDetector.io.header := header

    // GTY RX
    running := gty.io.gtwiz_reset_rx_done_out
    data := gty.io.rxdata_out(0 to 63).reversed
    header := gty.io.rxheader_out(0 to 1).reversed
    gty.io.rxgearboxslip_in := blockLock.io.do_slip
  }

  val tx = new ClockingArea(txClockDomain) {
    val running = Bool()
    val data = Bits(64 bits)
    val header = Bits(2 bits)

    // Idle Transmitter
    val idleTransmitter = IdleTransmitter()
    data := idleTransmitter.io.data
    header := idleTransmitter.io.header
    idleTransmitter.io.config_idle_pattern := BufferCC.withTag(io.config_idle_pattern)

    // GTY TX
    running := gty.io.gtwiz_reset_tx_done_out
    gty.io.txdata_in := data.reversed.resize(128)
    gty.io.txheader_in := header.reversed.resize(6)
    gty.io.txsequence_in := 0 // Always low for 64bit datapath
  }

  io.status_lock := BufferCC.withTag(rx.blockLock.io.status_lock)
  io.status_locked_for := BufferCC.withTag(rx.blockLock.io.status_locked_for)
  io.status_unlocked_for := BufferCC.withTag(rx.blockLock.io.status_unlocked_for)
  io.status_rx := BufferCC.withTag(rx.rxDetector.io.status_rx)
  io.status_power_good := gty.io.gtpowergood_out

  io.tx_running := tx.running

  io.rx_running := rx.running
  io.rx_header := rx.header
  io.rx_data := rx.data
  io.rx_block_lock := rx.blockLocked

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
