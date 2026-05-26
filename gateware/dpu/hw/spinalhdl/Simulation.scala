package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class Simulation() extends Component {
  val io = new Bundle {
    val txClock = in port Bool()
    val txClockActive = in port Bool()

    val rxClock = Vec.fill(4)(in port Bool())
    val rxClockActive = Vec.fill(4)(in port Bool())

    val otherBlocks = master Stream(Block())
  }

  val io_rx = Vec.fill(4)(Flow(Block()))
  val io_tx = Vec.fill(4)(Stream(Block()))

  def makeClockDomain(i: Int): ClockDomain = {
    val domain = ClockDomain(
      io.rxClock(i),
      !io.rxClockActive(i),
      config = ClockDomainConfig(resetKind = SYNC)
    )
    ClockDomainTag(domain)(io.rxClockActive(i))
    ClockDomainTag(domain)(io_rx(i))
    domain
  }

  val txClockDomain = ClockDomain(
    io.txClock,
    !io.txClockActive,
    config = ClockDomainConfig(resetKind = SYNC)
  )
  ClockDomainTag(txClockDomain)(io.txClockActive)
  ClockDomainTag(txClockDomain)(io_tx)

  val rxClockDomains = (0 until 4).map(makeClockDomain(_))

  io_tx.zip(io_rx).zip(rxClockDomains).map({ case ((tx, rx), rxDomain) => {
    val fifo = StreamFifoCC(Block(), 512, txClockDomain, rxDomain)
    fifo.io.push << tx
    fifo.io.pop.freeRun.asFlow >> rx
  }})

  val lanes = (0 to 3).map(i =>
    new Area {
      val rx = new ClockingArea(rxClockDomains(i)) {
        // Alignment locking
        val markerLock = MarkerLock(127)
        markerLock.io.input << io_rx(i)
      }
    }
  )

  val rx = new ClockingArea(txClockDomain) {
    val aligner = Aligner(rxClockDomains)
    for ((lane, area) <- aligner.io.lanes.zip(lanes)) {
      lane := area.rx.markerLock.io.output
    }

    new ResetArea(!aligner.io.locked, true) {
      val decoder = WideRxDecoder()
      decoder.io.input << aligner.io.output
      io.otherBlocks << decoder.io.pushBlocks
    }
  }

  val tx = new ClockingArea(txClockDomain) {
    // Generate 66b blocks
    val transmitter = PacketTransmitter()
    transmitter.io.sendPacket := False

    // Scramble and insert alignment
    val encoder = WideEncoder(7 bits)
    encoder.io.input << transmitter.io.output

    // Split blocks across lanes
    val streams = StreamFork(encoder.io.output, 4, true)
    for ((stream, i) <- streams.zipWithIndex) {
      io_tx(i) << stream.map(_(i))
    }
  }

  noIoPrefix()
}

object SimulationVerilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim"
  )

  config.generateVerilog(Simulation())
}
