package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class GTYClockGen(cd_name: String) extends Component {
  val io = new Bundle {
    val source = in port GTYClockSource()
    val active = out port Bool()
  }

  val async_reset = ~(io.source.prgdiv_done && io.source.pma_done)

  val bufg = BUFG_GT()
  bufg.io.CE := True
  bufg.io.CEMASK := False
  bufg.io.CLR := async_reset
  bufg.io.CLRMASK := False
  bufg.io.DIV := 0
  bufg.io.I := io.source.outclk

  val domain = ClockDomain.internal(cd_name)
  domain.clock := bufg.io.O
  domain.reset := !io.active

  io.active := !ResetCtrl.asyncAssertSyncDeassert(async_reset, domain)
}

case class Lane(module: String, gtyModule: String, rxClockDomain: ClockDomain, txClockDomain: ClockDomain, sysClockDomain: ClockDomain) extends Component {
  val io = new Bundle {
    // SerDes IO
    val gty_rx = in port DiffPair()
    val gty_tx = out port DiffPair()

    // Reference clock QPLL (control signals sync. to lane clock)
    val qpll = in port QPLLOutput()
    // Can ignore when sharing QPLL,
    // as long as the Lane driving it gets reset no later than the others
    val qpll_reset = out port Bool()

    // Clock output
    val rx_clock_source = out port GTYClockSource()
    val tx_clock_source = out port GTYClockSource()

    // TX data bus (synchronous to TX clock)
    // NOTE: Bit ordering is LSB-first, as in 802.3.
    // Bits 0 and 1 are the header, 2 to 65 are data.
    val tx = slave Stream(Block())
    val tx_running = out port Bool()

    // RX data bus (synchronous to RX clock)
    val rx = master Flow(Block())
    val rx_running = out port Bool()

    // Debug
    val loopback = in port Bool()  // Async
    val drp = slave(bus.wishbone.Wishbone(10, 16))  // Synchronous to sysClockDomain

    // Eye scan commands (sync. to sysClockDomain)
    val eye_poll = in port Bool()
    val eye_poll_done = out port Bool()
  }

  val gty = GTY(gtyModule, rxClk = rxClockDomain, txClk = txClockDomain)

  val rx = new ClockingArea(rxClockDomain) {
    val data = gty.io.rxdata_out(0 to 63).reversed
    val header = gty.io.rxheader_out(0 to 1).reversed
    // Register so we can safely CDC it
    val running = RegNext(gty.io.gtwiz_reset_rx_done_out)

    // Block locking
    // TODO: Redesign for stream interface for consistency
    val blockLock = BlockLock()
    blockLock.io.running := running
    blockLock.io.header := header
    gty.io.rxgearboxslip_in := blockLock.io.do_slip

    io.rx.payload.data := data
    io.rx.payload.header := header
    io.rx.valid := running && blockLock.io.locked

    io.rx_running := running

    val resetDone = RegNext(gty.io.rxresetdone_out)
  }

  val tx = new ClockingArea(txClockDomain) {
    // Register so we can safely CDC it
    val running = RegNext(gty.io.gtwiz_reset_tx_done_out)

    // We don't support TX pauses here
    io.tx.ready := running
    gty.io.txdata_in := io.tx.payload.data.reversed.resize(128)
    gty.io.txheader_in := io.tx.payload.header.reversed.resize(6)
    gty.io.txsequence_in := 0 // Always low for 64bit datapath

    io.tx_running := running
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

  // Loopback
  gty.io.loopback_in := Mux(io.loopback, B"3'b010", B"3'b000")

  // Eyescan
  gty.io.eyescantrigger_in := False
  gty.io.drpclk_in := ClockDomain.current.readClockWire
  // TODO: Get realignment procedure to work
  gty.io.eyescanreset_in := False
  gty.io.gtrxresetsel_in := False

  val cdLane = this.clockDomain
  sysClockDomain {
    val bridge = DrpBridge(cdLane, 10, 16)

    bridge.io.wishbone <> io.drp

    bridge.io.drprdy <> gty.io.drprdy_out
    bridge.io.drpen <> gty.io.drpen_in
    bridge.io.drpwe <> gty.io.drpwe_in
    bridge.io.drpaddr <> gty.io.drpaddr_in
    bridge.io.drpdo <> gty.io.drpdo_out
    bridge.io.drpdi <> gty.io.drpdi_in

    bridge.io.poll_active := io.eye_poll
    bridge.io.poll_addr := U"10'x253"
    // Check the eye state, pulse output if done
    io.eye_poll_done := bridge.io.poll_valid && bridge.io.wishbone.DAT_MISO(0)
  }

  this.definitionName = module
}
