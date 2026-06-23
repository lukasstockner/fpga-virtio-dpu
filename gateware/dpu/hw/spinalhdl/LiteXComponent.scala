package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping

case class QSFP() extends Component {
  val io = new Bundle {
    val ringbuf = RingBufferInterface()

    val drp_bus = slave(bus.wishbone.Wishbone(30, 32))
    val lane_clk = in port Bool()  // 150Mhz! Re-config GTY IP if changed!

    val qsfp_refclk = in port DiffPair()
    val qsfp_rx = in port Vec.fill(4)(DiffPair())
    val qsfp_tx = out port Vec.fill(4)(DiffPair())

    val status_block_lock = out port Bits(4 bits)
    val status_marker_lock = out port Bits(4 bits)
    val status_aligned = out port Bool()
    val status_overflow = out port Bool()

    val status_qpll_lock = out port Bool()
    val status_rx_clock = out port Bits(4 bits)
    val status_tx_clock = out port Bool()
    val status_rx_running = out port Bits(4 bits)
    val status_tx_running = out port Bits(4 bits)

    val counter_block_lock_for = out port Vec.fill(4)(UInt(48 bits))
    val counter_marker_lock_for = out port Vec.fill(4)(UInt(48 bits))
    val counter_aligned_for = out port UInt(48 bits)
    val counter_idle_blocks = out port UInt(64 bits)
    val counter_ordered_blocks = out port UInt(64 bits)
    val counter_packet_blocks = out port UInt(64 bits)
    val counter_invalid_blocks = out port UInt(64 bits)

    val command_reset_pma = in port Bool()
    val command_transmit_packet = in port Bool()
    val command_eye_poll = in port Bits(4 bits)
    val command_eye_align = in port Bits(4 bits)

    val done_eye_poll = out port Bits(4 bits)
    val done_eye_align = out port Bits(4 bits)

    val control_loopback = in port Bool()
  }

  val txClockGen = GTYClockGen("tx")
  // NOTE: Clockgen can be shared across lanes - 802.3 specifies that all lanes
  // are on the same clock, merely with phase/skew differences (which the async
  // gearbox and alignment process take care of).
  val txClockDomain = txClockGen.domain

  // TODO: Also share this clock - 802.3 specifies that all lanes
  // are on the same clock, merely with phase/skew differences (which the async
  // gearbox and alignment process take care of).
  val rxClockGens = (0 until 4).map(i => GTYClockGen("rx_" + i))
  val rxClockDomains = rxClockGens.map(_.domain)

  val laneClockDomain = new ClockDomain(io.lane_clk, Bool().setName("lane_reset").addAttribute(KeepAttribute.keep))
  val laneReset = (ClockDomain.current.readResetWire | io.command_reset_pma)
  laneClockDomain.reset := ResetCtrl.asyncAssertSyncDeassert(laneReset, laneClockDomain)

  val sysClockDomain = ClockDomain.current

  // Buffer incoming 156.25MHz reference clock
  val refClockBuffer = IBUFDS_GTE4(2, 0)
  refClockBuffer.io.I := io.qsfp_refclk.p
  refClockBuffer.io.IB := io.qsfp_refclk.n
  refClockBuffer.io.CEB := False

  // Instantiate GTY_COMMON block, containing the QPLL
  val gtyCommon = laneClockDomain(GTYCommon())
  gtyCommon.io.qpll0_refclk := refClockBuffer.io.O

  val ring = RingBufferCC(Block(), 4, 512, txClockDomain, ClockDomain.current)
  ring.io.iface <> io.ringbuf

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

    val lane = laneClockDomain(Lane(module, gtyModule, rxClockDomains(i), txClockDomain, sysClockDomain))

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

    // Perform block and alignment locking on this lane
    val rx = new ClockingArea(rxClockDomains(i)) {
      // 66b block locking
      val locked = RegNext(lane.io.rx.valid)

      val lockedFor = Reg(UInt(48 bits))
      when (locked) {
        lockedFor := lockedFor + 1
      } otherwise {
        lockedFor := 0
      }

      // Alignment marker locking
      val markerLock = MarkerLock(16383)
      markerLock.io.input << lane.io.rx
      val aligned = RegNext(markerLock.io.output.locked)

      val alignedFor = Reg(UInt(48 bits))
      when (aligned) {
        alignedFor := alignedFor + 1
      } otherwise {
        alignedFor := 0
      }
    }

    // Hook up debug ports
    val drp = new Wishbone(io.drp_bus.config)
    WishboneAdapter(drp, lane.io.drp, true, true, false)
    lane.io.loopback := io.control_loopback

    // Hook up eye
    lane.io.eye_poll := io.command_eye_poll(i)
    lane.io.eye_align := io.command_eye_align(i)
    io.done_eye_poll(i) := lane.io.eye_poll_done
    io.done_eye_align(i) := lane.io.eye_align_done
  })
  // Synchronize status into system clock domain
  for ((lane, i) <- lanes.zipWithIndex) {
    io.status_marker_lock(i) := BufferCC.withTag(lane.rx.aligned)
    io.status_block_lock(i) := BufferCC.withTag(lane.rx.locked)
    io.status_rx_running(i) := BufferCC.withTag(lane.lane.io.rx_running)
    io.status_tx_running(i) := BufferCC.withTag(lane.lane.io.tx_running)
    io.status_rx_clock(i) := BufferCC.withTag(rxClockGens(i).io.active)

    io.counter_block_lock_for(i) := BufferCC.withTag(lane.rx.lockedFor)
    io.counter_marker_lock_for(i) := BufferCC.withTag(lane.rx.alignedFor)
  }
  io.status_qpll_lock := BufferCC(gtyCommon.io.qpll0.lock)
  io.status_tx_clock := BufferCC.withTag(txClockGen.io.active)
  // Mux DRP bus
  val drp = WishboneDecoder(io.drp_bus, lanes.zipWithIndex.map({
    case (lane, i) => (lane.drp, MaskMapping(i * 0x400, 0xC00))
  }))

  val rx = new ClockingArea(txClockDomain) {
    // Lane aligner
    val aligner = Aligner(rxClockDomains)
    for ((alignerLane, lane) <- aligner.io.lanes.zip(lanes)) {
      alignerLane := lane.rx.markerLock.io.output
    }
    val aligned = aligner.io.locked

    // Aligner status
    val alignedFor = Reg(UInt(48 bits))
    when (aligned) {
      alignedFor := alignedFor + 1
    } otherwise {
      alignedFor := 0
    }

    val resetArea = new ResetArea(!aligned, true) {
      val decoder = WideRxDecoder()
      decoder.io.input << aligner.io.output
      ring.io.push << decoder.io.pushBlocks
    }
    val decoder = resetArea.decoder
  }
  // Synchronize status into system clock domain
  io.status_aligned := BufferCC.withTag(rx.aligned)
  io.status_overflow := BufferCC.withTag(rx.aligner.io.overflow)

  io.counter_aligned_for := BufferCC.withTag(rx.alignedFor)
  io.counter_idle_blocks := BufferCC.withTag(rx.decoder.io.idleBlocks)
  io.counter_ordered_blocks := BufferCC.withTag(rx.decoder.io.orderedBlocks)
  io.counter_packet_blocks := BufferCC.withTag(rx.decoder.io.packetBlocks)
  io.counter_invalid_blocks := BufferCC.withTag(rx.decoder.io.invalidBlocks)

  val toggleTransmitPacket = Reg(Bool).toggleWhen(io.command_transmit_packet)
  val tx = new ClockingArea(txClockDomain) {
    val commandTransmitPacket = BufferCC.withTag(toggleTransmitPacket).edge()

    // Generate 66b blocks
    val transmitter = PacketTransmitter()
    transmitter.io.sendPacket := commandTransmitPacket

    // Scramble and insert alignment
    val encoder = WideEncoder(14 bits)
    encoder.io.input << transmitter.io.output

    // Split blocks across lanes
    val streams = StreamFork(encoder.io.output, 4, true)
    for (((lane, stream), i) <- lanes.zip(streams).zipWithIndex) {
      lane.lane.io.tx << stream.map(_(i))
    }
  }

  noIoPrefix()
}

/*
 *
 */

object QSFPVerilog extends App {
  def addTags(c: Component) = {
    c.walkComponents(cc => {
      // Remove "keep_hierarchy" attributes
      cc.removeTags(cc.getTags().filter {
        case f: AttributeString => f.getName == "keep_hierarchy"
        case _                  => false
      })
      // Add "keep" attributes to false path sources
      cc.dslBody.walkStatements {
        case s: SpinalTagReady =>
          s.foreachTag {
            case tag: crossClockFalsePath =>
              tag.source.map { s => s.addAttribute(KeepAttribute.keep) }
            case _ =>
          }
        case _ =>
      }
    })
    c
  }

  val config = SpinalConfig(
    targetDirectory = "hw/gen/synth",
    privateNamespace = true,
    genLineComments = true
  )

  val report = config.generateVerilog(addTags(QSFP()))
  val extractor = new TimingExtractorXdcCustom
  TimingExtractorCustom(report, extractor)
  extractor.close()
}
