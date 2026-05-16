package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class Top() extends Component {
  val io = new Bundle {
    val leds = out port Bits(8 bits)
    val buttons = in port Bits(4 bits)
    val clk50mhz = in port Bool()
    val qsfp_refclk_p = in port Bool()
    val qsfp_refclk_n = in port Bool()
    val qsfp_rx_p = in port Bits(4 bits)
    val qsfp_rx_n = in port Bits(4 bits)
    val qsfp_tx_p = out port Bits(4 bits)
    val qsfp_tx_n = out port Bits(4 bits)
  }

  val txClockGen = GTYClockGen()
  // NOTE: Clockgen can be shared across lanes - 802.3 specifies that all lanes
  // are on the same clock, merely with phase/skew differences (which the async
  // gearbox and alignment process take care of).
  val txClockDomain = txClockGen.makeClockDomain()

  // Buffer incoming 156.25MHz reference clock
  val refClockBuffer = IBUFDS_GTE4(2, 0)
  refClockBuffer.io.I := io.qsfp_refclk_p
  refClockBuffer.io.IB := io.qsfp_refclk_n
  refClockBuffer.io.CEB := False

  // Instantiate GTY_COMMON block, containing the QPLL
  val gtyCommon = GTYCommon()
  gtyCommon.io.qpll0_refclk := refClockBuffer.io.O

  // Reset signals
  val resetVio = Bool()
  val resetButton = Bool()

  // Generate app clock from (buffered) 50MHz input.
  // Reset is synchronous and sourced from either the button or VIO.
  val appClockDomain = ClockDomain.internal("app")
  val appClockBuffer = BUFG()
  appClockBuffer.io.I := io.clk50mhz
  appClockDomain.clock := appClockBuffer.io.O
  appClockDomain.reset := resetButton | resetVio

  val app = new ClockingArea(appClockDomain) {
    // Synchronize input
    val buttons = BufferCC(io.buttons, inputAttributes = List(crossClockFalsePath(source = Some(io.buttons))))

    // Synchronously drive reset
    resetButton := buttons(0)

    val statusLocked = Bits(4 bits)
    val statusAligned = Bits(4 bits)
    val statusRx = List(RXStatus(), RXStatus(), RXStatus(), RXStatus())
    val configIdlePattern = List(Reg(Bits(4 bits)), Reg(Bits(4 bits)), Reg(Bits(4 bits)), Reg(Bits(4 bits)))
    val statusLockedFor = List(Reg(UInt(48 bits)), Reg(UInt(48 bits)), Reg(UInt(48 bits)), Reg(UInt(48 bits)))
    val statusAlignedFor = List(Reg(UInt(48 bits)), Reg(UInt(48 bits)), Reg(UInt(48 bits)), Reg(UInt(48 bits)))
    val statusAlignedLane = List(Reg(UInt(2 bits)), Reg(UInt(2 bits)), Reg(UInt(2 bits)), Reg(UInt(2 bits)))

    val rxClockGens = List(GTYClockGen(), GTYClockGen(), GTYClockGen(), GTYClockGen())
    val rxClockDomains = List(rxClockGens(0).makeClockDomain(), rxClockGens(1).makeClockDomain(), rxClockGens(2).makeClockDomain(), rxClockGens(3).makeClockDomain())

    val lanes = List(
      Lane("LaneA", "gty_qsfp_a", rxClockDomains(0), txClockDomain),
      Lane("LaneB", "gty_qsfp_b", rxClockDomains(1), txClockDomain),
      Lane("LaneC", "gty_qsfp_c", rxClockDomains(2), txClockDomain),
      Lane("LaneD", "gty_qsfp_d", rxClockDomains(3), txClockDomain)
    )
    for (i <- 0 to 3) {
      val lane = lanes(i)
      if (i == 0) {
        // Generate TX logic clock from lane A
        txClockGen.drive(lane.io.tx_clock_source)
        // Control QPLL from lane A's reset block
        gtyCommon.io.qpll0_reset := lane.io.qpll_reset
      }
      rxClockGens(i).drive(lane.io.rx_clock_source)
      lane.io.gty_rx.p := io.qsfp_rx_p(i)
      lane.io.gty_rx.n := io.qsfp_rx_n(i)
      io.qsfp_tx_p(i) := lane.io.gty_tx.p
      io.qsfp_tx_n(i) := lane.io.gty_tx.n
      lane.io.qpll := gtyCommon.io.qpll0

      val tx = new ClockingArea(txClockDomain) {
        val gen = IdleTransmitter()
        gen.io.stream >> lane.io.tx
        gen.io.config_idle_pattern := BufferCC.withTag(configIdlePattern(i))
      }

      val rx = new ClockingArea(rxClockDomains(i)) {
        // Alignment locking
        val alignLock = AlignmentLock()
        alignLock.io.raw << lane.io.rx

        // Block counting
        val status = RXDetector()
        status.io.stream << alignLock.io.aligned

        val lockedFor = Reg(UInt(48 bits))
        when (lane.io.rx.valid) {
          lockedFor := lockedFor + 1
        } otherwise {
          lockedFor := 0
        }

        val alignedFor = Reg(UInt(48 bits))
        when (alignLock.io.locked) {
          alignedFor := alignedFor + 1
        } otherwise {
          alignedFor := 0
        }

        val locked = RegNext(lane.io.rx.valid)
      }

      statusAlignedLane(i) := BufferCC.withTag(rx.alignLock.io.lane)
      statusAlignedFor(i) := BufferCC.withTag(rx.alignedFor)
      statusAligned(i) := BufferCC.withTag(rx.alignLock.io.locked)

      statusLockedFor(i) := BufferCC.withTag(rx.lockedFor)
      statusLocked(i) := BufferCC.withTag(rx.locked)

      statusRx(i) := BufferCC.withTag(rx.status.io.status)

      io.leds(i) := rx.locked
      io.leds(4+i) := rx.alignLock.io.locked
    }

    val vio = VIO()
    vio.io.probe_in0 := (statusAlignedLane(3)(0) ## statusAlignedLane(2)(0) ## statusAlignedLane(1)(0) ## statusAlignedLane(0)(0))
    vio.io.probe_in1 := (statusAlignedLane(3)(1) ## statusAlignedLane(2)(1) ## statusAlignedLane(1)(1) ## statusAlignedLane(0)(1))
    vio.io.probe_in2 := statusLocked
    vio.io.probe_in3 := statusAligned
    vio.io.probe_in4 := statusLockedFor(0)
    vio.io.probe_in5 := statusLockedFor(1)
    vio.io.probe_in6 := statusLockedFor(2)
    vio.io.probe_in7 := statusLockedFor(3)
    vio.io.probe_in8 := statusAlignedFor(0)
    vio.io.probe_in9 := statusAlignedFor(1)
    vio.io.probe_in10 := statusAlignedFor(2)
    vio.io.probe_in11 := statusAlignedFor(3)
    vio.io.probe_in12 := statusRx(0).asBits
    vio.io.probe_in13 := statusRx(1).asBits
    vio.io.probe_in14 := statusRx(2).asBits
    vio.io.probe_in15 := statusRx(3).asBits
    configIdlePattern(0) := vio.io.probe_out1
    configIdlePattern(1) := vio.io.probe_out2
    configIdlePattern(2) := vio.io.probe_out3
    configIdlePattern(3) := vio.io.probe_out4
    resetVio := vio.io.probe_out0
  }

  noIoPrefix()
}

object TopVerilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/synth"
  )

  val report = config.generateVerilog(Top())
  val extractor = new TimingExtractorXdcCustom
  TimingExtractor(report, extractor)
  extractor.close()
}

/* TODO:
 - Lane Alignment module
 - BaseR testsuite (generate bitstream in Python)
 - Investigate (De)scramble latency and interaction with alignment skip
 - Own Gearbox (64:66 with slip)
 - Own Gearbox (128:330 with slip) into 5xblock detect
 - Go back to full 4xLane IP block with integrated clockgen
   - Will eventually want configurable 4x10G, 4x25G, 40G and 100G
 */
