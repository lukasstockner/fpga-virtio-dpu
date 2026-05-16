package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class Simulation() extends Component {
  val io = new Bundle {
    val reset = in port Bool()
    val clk50mhz = in port Bool()

    val txClock = in port Bool()
    val txClockActive = in port Bool()

    val rxClock = Vec.fill(4)(in port Bool())
    val rxClockActive = Vec.fill(4)(in port Bool())

    val tx = Vec.fill(4)(master Stream(Block()))
    val rx = Vec.fill(4)(slave Flow(Block()))

    val status = out port RXStatus()
  }

  def makeClockDomain(i: Int): ClockDomain = {
    val domain = ClockDomain(
      io.rxClock(i),
      !io.rxClockActive(i),
      config = ClockDomainConfig(resetKind = SYNC)
    )
    ClockDomainTag(domain)(io.rxClockActive(i))
    ClockDomainTag(domain)(io.rx(i))
    domain
  }

  val txClockDomain = ClockDomain(
    io.txClock,
    !io.txClockActive,
    config = ClockDomainConfig(resetKind = SYNC)
  )
  ClockDomainTag(txClockDomain)(io.txClockActive)
  ClockDomainTag(txClockDomain)(io.tx)
  ClockDomainTag(txClockDomain)(io.status)

  // Generate app clock from (buffered) 50MHz input.
  // Reset is synchronous and sourced from either the button or VIO.
  val appClockDomain = ClockDomain.internal("app")
  appClockDomain.clock := io.clk50mhz
  appClockDomain.reset := io.reset

  val app = new ClockingArea(appClockDomain) {
    val rxClockDomains = List(
      makeClockDomain(0),
      makeClockDomain(1),
      makeClockDomain(2),
      makeClockDomain(3)
    )

    val txMarkers =
      List(0xb8896f477690L, 0x193b0fe6c4f0L, 0x649a3a9b65c5L, 0xc2865d3d79a2L)

    val laneAreas = (0 to 3).map(i =>
      new Area {
        val tx = new ClockingArea(txClockDomain) {
          val gen = IdleTransmitter(txMarkers(i))
          gen.io.stream >> io.tx(i)
        }

        val rx = new ClockingArea(rxClockDomains(i)) {
          // Alignment locking
          val alignLock = AlignmentLock(127)
          alignLock.io.raw << io.rx(i)

          val lockedFor = Reg(UInt(48 bits))
          when(io.rx(i).valid) {
            lockedFor := lockedFor + 1
          } otherwise {
            lockedFor := 0
          }

          val alignedFor = Reg(UInt(48 bits))
          when(alignLock.io.aligned.locked) {
            alignedFor := alignedFor + 1
          } otherwise {
            alignedFor := 0
          }

          val locked = RegNext(io.rx(i).valid)
        }
      }
    )

    val rx = new ClockingArea(txClockDomain) {
      val aligner = Aligner(rxClockDomains)
      for ((lane, area) <- aligner.io.lanes.zip(laneAreas)) {
        lane := area.rx.alignLock.io.aligned
      }
      val resetArea = new ResetArea(!aligner.io.locked, true) {
        val status = WideRxDetector()
        status.io.aligned << aligner.io.aligned
        io.status := status.io.status
      }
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
