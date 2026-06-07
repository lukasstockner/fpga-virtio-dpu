package loopback

import spinal.core._
import spinal.lib._

case class BERT() extends Component {
  val io = new Bundle {
    val qsfp_refclk = in port DiffPair()
    val qsfp_rx = in port Vec.fill(4)(DiffPair())
    val qsfp_tx = out port Vec.fill(4)(DiffPair())

    val status_good = out port Vec.fill(4)(UInt(64 bits))
    val status_bad = out port Vec.fill(4)(UInt(64 bits))

    val command_reset_pma = in port Bool()
  }

  val txClockGen = GTYClockGen("tx")
  // NOTE: Clockgen can be shared across lanes - 802.3 specifies that all lanes
  // are on the same clock, merely with phase/skew differences (which the async
  // gearbox and alignment process take care of).
  val txClockDomain = txClockGen.domain

  // Buffer incoming 156.25MHz reference clock
  val refClockBuffer = IBUFDS_GTE4(2, 0)
  refClockBuffer.io.I := io.qsfp_refclk.p
  refClockBuffer.io.IB := io.qsfp_refclk.n
  refClockBuffer.io.CEB := False

  // Instantiate GTY_COMMON block, containing the QPLL
  val gtyCommon = GTYCommon()
  gtyCommon.io.qpll0_refclk := refClockBuffer.io.O

  val rxClockGens = (0 until 4).map(i => GTYClockGen("rx_" + i))
  val rxClockDomains = rxClockGens.map(_.domain)

  val lanes = (0 to 3).map(i => new Area {
    val module = i match {
      case 0 => "LaneA"
      case 1 => "LaneB"
      case 2 => "LaneC"
      case 3 => "LaneD"
    }
    val gtyModule = i match {
      case 0 => "gty_qsfp_a"
      case 1 => "gty_qsfp_b"
      case 2 => "gty_qsfp_c"
      case 3 => "gty_qsfp_d"
    }

    val laneArea = new ResetArea(io.command_reset_pma, true) {
      val lane = Lane(module, gtyModule, rxClockDomains(i), txClockDomain, null)
    }
    val lane = laneArea.lane

    // Generate RX clock from CDR
    rxClockGens(i).io.source := lane.io.rx_clock_source
    // Supply reference clock
    lane.io.qpll := gtyCommon.io.qpll0
    if (i == 0) {
      // Generate TX logic clock from lane A
      txClockGen.io.source := lane.io.tx_clock_source
      // Control QPLL from lane A's reset block
      gtyCommon.io.qpll0_reset := lane.io.qpll_reset
    }

    // Hook up SerDes lanes
    lane.io.gty_rx := io.qsfp_rx(i)
    io.qsfp_tx(i) := lane.io.gty_tx

    val rx = new ClockingArea(rxClockDomains(i)) {
      val descramble = Descramble(1)
      descramble.io.in_data << lane.io.rx.toStream.map(Vec(_))
      val data = descramble.io.out_data.map(_(0)).freeRun

      val good = Reg(UInt(64 bits)) init 0
      val bad = Reg(UInt(64 bits)) init 0

      val prev = Reg(UInt(64 bits))
      when (data.fire) {
        val next = data.payload.data.asUInt
        prev := next
        when (data.payload.header ===B"2'b10" && next === (prev + 1)) {
          good := good + 1
        } otherwise {
          bad := bad + 1
        }
      }
    }
    val tx = new ClockingArea(txClockDomain) {
      val counter = Reg(UInt(64 bits)) init 0
      val scrambler = Scramble(1)
      scrambler.io.in_data.payload := Vec(Block().data(counter.asBits))
      scrambler.io.in_data.valid := True
      when (scrambler.io.in_data.fire) {
        counter := counter + 1
      }
      lane.io.tx << scrambler.io.out_data.map(_(0))
    }
  })
  // Synchronize status into system clock domain
  for ((lane, i) <- lanes.zipWithIndex) {
    io.status_good(i) := BufferCC.withTag(lane.rx.good)
    io.status_bad(i) := BufferCC.withTag(lane.rx.bad)
  }

  noIoPrefix()
}

/*
 *
 */

object BERTVerilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/synth",
    privateNamespace = true,
    genLineComments = true
  )

  val report = config.generateVerilog(BERT())
  val extractor = new TimingExtractorXdcCustom
  TimingExtractorCustom(report, extractor)
  extractor.close()
}
