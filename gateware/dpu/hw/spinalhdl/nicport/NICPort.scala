package spinalhdl.nicport

import spinalhdl._
import spinalhdl.ip._

import spinal.core._
import spinal.lib._

case class NICPortControl() extends Bundle {
  val loopback = Bool()
  val autoneg = Bool()
  val autoneg_page = Vec.fill(4)(Bits(48 bits))
}

case class NICPortStatus() extends Bundle {
  val block_lock = Bits(4 bits)
  val marker_lock = Bits(4 bits)
  val aligned = Bool()
  val overflow = Bool()

  val qpll_lock = Bool()
  val rx_clock = Bits(4 bits)
  val tx_clock = Bool()
  val rx_running = Bits(4 bits)
  val tx_running = Bits(4 bits)

  val autoneg = Vec.fill(4)(AutonegRXStatus())
}

case class NICPortCounters() extends Bundle {
  val block_lock_for = Vec.fill(4)(UInt(48 bits))
  val marker_lock_for = Vec.fill(4)(UInt(48 bits))
  val aligned_for = UInt(48 bits)
  val idle_blocks = UInt(64 bits)
  val ordered_blocks = UInt(64 bits)
  val packet_blocks = UInt(64 bits)
  val invalid_blocks = UInt(64 bits)
}

case class NICPortCommands() extends Bundle {
  val reset_pma = Bool()
  val eye_poll = Bits(4 bits)
  val autoneg_rx = Bits(4 bits)
}

case class NICPortDone() extends Bundle {
  val eye_poll = Bits(4 bits)
  val autoneg_rx = Bits(4 bits)
}

case class NICPort(with_phy: Boolean, with_drp: Boolean, alignmentWidth: BitCount) extends Component {
  val io = new Bundle {
    val lane_clk = in port Bool() // 100Mhz! Re-config GTY IP if changed!

    val qsfp_refclk = with_phy generate (in port DiffPair())
    val qsfp_rx = with_phy generate (in port Vec.fill(4)(DiffPair()))
    val qsfp_tx = with_phy generate (out port Vec.fill(4)(DiffPair()))

    val drp = with_drp generate Vec.fill(4)(slave(bus.wishbone.Wishbone(10, 16)))

    val status = out port NICPortStatus()
    val counters = out port NICPortCounters()
    val control = in port NICPortControl()
    val commands = in port NICPortCommands()
    val done = out port NICPortDone()

    val packets_rx = master Flow(Fragment(PacketData()))
    val packets_tx = slave Stream(Fragment(PacketData()))
    val packets_tx_frontpad = in port UInt(5 bits)
  }

  val txClockGen = GTYClockGen("tx", with_phy)
  // NOTE: Clockgen can be shared across lanes - 802.3 specifies that all lanes
  // are on the same clock, merely with phase/skew differences (which the async
  // gearbox and alignment process take care of).
  val cdTx = txClockGen.domain

  // TODO: Also share this clock - 802.3 specifies that all lanes
  // are on the same clock, merely with phase/skew differences (which the async
  // gearbox and alignment process take care of).
  val rxClockGens = (0 until 4).map(i => GTYClockGen("rx_" + i, with_phy))
  val cdRx = rxClockGens.map(_.domain)

  val cdLane = new ClockDomain(
    io.lane_clk,
    Bool().setName("lane_reset").addAttribute(KeepAttribute.keep)
  )
  val laneReset = (ClockDomain.current.readResetWire | io.commands.reset_pma)
  cdLane.reset := ResetCtrl.asyncAssertSyncDeassert(laneReset, cdLane)

  val cdSys = ClockDomain.current

  val qpllReset = Bool()
  val qpllOut = QPLLOutput()
  if (with_phy) {
    // Buffer incoming 156.25MHz reference clock
    val refClockBuffer = IBUFDS_GTE4(2, 0)
    refClockBuffer.io.I := io.qsfp_refclk.p
    refClockBuffer.io.IB := io.qsfp_refclk.n
    refClockBuffer.io.CEB := False

    // Instantiate GTY_COMMON block, containing the QPLL
    val gtyCommon = cdLane(GTYCommon())
    gtyCommon.io.qpll0_refclk := refClockBuffer.io.O
    qpllOut := gtyCommon.io.qpll0
    gtyCommon.io.qpll0_reset := qpllReset
  } else {
    qpllOut.lock := True
    qpllOut.outclk := False
    qpllOut.outrefclk := False
  }

  val autonegReg = RegNext(io.control.autoneg)
  val lanes = List("a", "b", "c", "d").zipWithIndex.map{case (ident, i) =>
    new Area {
      val lane = cdLane(Lane(ident, cdRx(i), cdTx, cdSys))

      // Generate RX clock from CDR
      rxClockGens(i).io.source := lane.io.rx_clock_source
      // Supply reference clock
      lane.io.qpll := qpllOut
      if (i == 0) {
        // Generate TX logic clock from lane A
        txClockGen.io.source := lane.io.tx_clock_source
        // Control QPLL from lane A's reset block
        qpllReset := lane.io.qpll_reset
      }

      // Hook up SerDes lanes
      if (with_phy) {
        lane.io.gty_rx := io.qsfp_rx(i)
        io.qsfp_tx(i) := lane.io.gty_tx
      } else {
        lane.io.gty_rx.n := False
        lane.io.gty_rx.p := False
      }

      // Perform block and alignment locking on this lane
      val toggleAutoneg = Reg(Bool).toggleWhen(io.commands.autoneg_rx(i))
      val rx = new ClockingArea(cdRx(i)) {
        val running = lane.io.rx.valid

        // Autonegotiation
        val autoneg = AutonegRX()
        autoneg.io.rx_command := BufferCC.withTag(toggleAutoneg).edge()
        val toggleAutonegDone = Reg(Bool).toggleWhen(autoneg.io.rx_done)

        // Block locking
        val blockLock = BlockLock()
        val locked = blockLock.io.blocks.valid
        val lockedFor = Reg(UInt(48 bits))
        when(locked) {
          lockedFor := lockedFor + 1
        } otherwise {
          lockedFor := 0
        }

        // Forward RX data based on autoneg command
        val doAutoneg = BufferCC.withTag(autonegReg)
        lane.io.rx.takeWhen(!doAutoneg) >> blockLock.io.raw
        lane.io.rx.takeWhen(doAutoneg) >> autoneg.io.raw
        // 802.3 says that autoneg and regular PHY should attempt to lock onto the signal
        // in parallel, but that would require each to have its own bitslip gearbox,
        // so keep it exclusive for now. We can emulate that behavior by toggling back and forth.
        lane.io.rx_slip := Mux(doAutoneg, autoneg.io.do_slip, blockLock.io.do_slip)

        // Alignment marker locking
        val markerLock = MarkerLock((1 << alignmentWidth.value) - 1)
        markerLock.io.input << blockLock.io.blocks
        val aligned = markerLock.io.output.locked

        val alignedFor = Reg(UInt(48 bits))
        when(aligned) {
          alignedFor := alignedFor + 1
        } otherwise {
          alignedFor := 0
        }
      }
      io.done.autoneg_rx(i) := BufferCC.withTag(rx.toggleAutonegDone).edge()

      val autonegPage = RegNext(io.control.autoneg_page(i))
      val tx = new ClockingArea(cdTx) {
        val running = lane.io.tx.ready

        val autoneg = AutonegTX()
        autoneg.io.page := BufferCC.withTag(autonegPage)

        // Forward TX data based on autoneg command
        val blocks = Stream(Block())
        when (BufferCC.withTag(autonegReg)) {
          lane.io.tx.payload := autoneg.io.tx
          lane.io.tx.valid := True
          blocks.setBlocked()
        } otherwise {
          lane.io.tx << blocks
        }
      }

      if (with_drp) {
        // Hook up debug ports
        lane.io.drp <> io.drp(i)
        lane.io.loopback := io.control.loopback

        // Hook up eye
        lane.io.eye_poll := io.commands.eye_poll(i)
        io.done.eye_poll(i) := lane.io.eye_poll_done
      } else {
        lane.io.drp.CYC := False
        lane.io.drp.STB := False
        lane.io.drp.WE := False
        lane.io.drp.ADR := U(0)
        lane.io.drp.DAT_MOSI := B(0)
        lane.io.loopback := False
        lane.io.eye_poll := False
        io.done.eye_poll(i) := False
      }
    }
  }

  val rx = new ClockingArea(cdTx) {
    // Lane aligner
    val aligner = Aligner(cdRx)
    for ((alignerLane, lane) <- aligner.io.lanes.zip(lanes)) {
      alignerLane := lane.rx.markerLock.io.output
    }
    val aligned = aligner.io.locked

    // Aligner status
    val alignedFor = Reg(UInt(48 bits))
    when(aligned) {
      alignedFor := alignedFor + 1
    } otherwise {
      alignedFor := 0
    }

    val resetArea = new ResetArea(!aligned, true) {
      val descrambler = Descramble(4)
      val decoder = BlockDecoder4()
      val framer = BlockFramer()
      val fcs = ReceiveFCS()

      aligner.io.output >> descrambler.io.input
      descrambler.io.output >> decoder.io.input
      decoder.io.output >> framer.io.input
      framer.io.output >> fcs.io.input
      fcs.io.output >> io.packets_rx
    }
    val decoder = resetArea.decoder
  }

  val tx = new ClockingArea(cdTx) {
    val fcs = SendFCS()
    val encoder = BlockEncoder()
    val scrambler = Scramble(4)
    val alignment = AlignmentInserter(alignmentWidth)

    io.packets_tx >> fcs.io.input
    io.packets_tx_frontpad <> fcs.io.inputFrontPad
    fcs.io.output >> encoder.io.input
    encoder.io.output >> scrambler.io.input
    scrambler.io.output >> alignment.io.input

    // Split blocks across lanes
    val streams = StreamFork(alignment.io.output, 4, true)
    for (((lane, stream), i) <- lanes.zip(streams).zipWithIndex) {
      lane.tx.blocks << stream.map(_(i))
    }
  }

  // Synchronize status into system clock domain
  for ((lane, i) <- lanes.zipWithIndex) {
    io.status.marker_lock(i) := BufferCC.withTag(lane.rx.aligned)
    io.status.block_lock(i) := BufferCC.withTag(lane.rx.locked)
    io.status.rx_running(i) := BufferCC.withTag(lane.rx.running)
    io.status.tx_running(i) := BufferCC.withTag(lane.tx.running)
    io.status.rx_clock(i) := BufferCC.withTag(rxClockGens(i).io.active)
    io.status.autoneg(i) := BufferCC.withTag(lane.rx.autoneg.io.status)

    io.counters.block_lock_for(i) := BufferCC.withTag(lane.rx.lockedFor)
    io.counters.marker_lock_for(i) := BufferCC.withTag(lane.rx.alignedFor)
  }
  io.status.qpll_lock := BufferCC(qpllOut.lock)
  io.status.tx_clock := BufferCC.withTag(txClockGen.io.active)
  io.status.aligned := BufferCC.withTag(rx.aligned)
  io.status.overflow := BufferCC.withTag(rx.aligner.io.overflow)

  // Synchronize counters into system clock domain
  // Note: This is technically not 100% safe since individual bits might
  // be skewed by a clock cycle, but the counters are purely diagnostic
  // so whatever.
  io.counters.aligned_for := BufferCC.withTag(rx.alignedFor)
  // TODO: Bring back stats
  io.counters.idle_blocks := U(0)
  io.counters.ordered_blocks := U(0)
  io.counters.packet_blocks := U(0)
  io.counters.invalid_blocks := U(0)
}
