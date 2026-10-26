package spinalhdl

import spinalhdl.pcie._
import spinalhdl.nicport._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping
import spinal.lib.bus.amba4.axilite.AxiLite4

case class Status() extends Bundle {
  val nic = NICPortStatus()
  val pcie = PCIeStatus()
}

case class Control() extends Bundle {
  val nic = NICPortControl()
  val pcie = PCIeControl()
}

case class Commands() extends Bundle {
  val nic_reset_pma = Bool()
  val nic_transmit_packet = Bool()
  val eye_poll = Bits(8 bits)
  val cfg_read_pop = Bool()
  val pcie_write_address_set = Bool()
}

case class Done() extends Bundle {
  val eye_poll = Bits(8 bits)
}

case class QSFP() extends Component {
  val io = new Bundle {
    val drp_bus = slave(bus.wishbone.Wishbone(30, 32))
    val lane_clk = in port Bool() // 100Mhz! Re-config GTY IP if changed!

    val qsfp_refclk = in port DiffPair()
    val qsfp_rx = in port Vec.fill(4)(DiffPair())
    val qsfp_tx = out port Vec.fill(4)(DiffPair())

    val pcie_refclk = in port DiffPair()
    val pcie_rx = in port Vec.fill(4)(DiffPair())
    val pcie_tx = out port Vec.fill(4)(DiffPair())
    val pcie_reset_n = in port Bool()

    val dma_bus = master(AxiLite4(32, 32))

    val status = out port Status()
    val counters = out port NICPortCounters()
    val control = in port Control()
    val commands = in port Commands()
    val done = out port Done()
  }

  io.dma_bus.readCmd.setUnprivileged
  io.dma_bus.readCmd.payload.addr := U(0)
  io.dma_bus.readCmd.valid := False
  io.dma_bus.readRsp.ready := True

  val nicPort = new NICPort();
  nicPort.io.qsfp_refclk <> io.qsfp_refclk
  nicPort.io.qsfp_rx <> io.qsfp_rx
  nicPort.io.qsfp_tx <> io.qsfp_tx
  nicPort.io.lane_clk <> io.lane_clk
  nicPort.io.status <> io.status.nic
  nicPort.io.counters <> io.counters
  nicPort.io.control <> io.control.nic
  nicPort.io.commands.reset_pma <> io.commands.nic_reset_pma
  nicPort.io.commands.transmit_packet <> io.commands.nic_transmit_packet

  val pcie = new PcieSystem(false, true, true, true, 1 bits, 16384, 8);
  pcie.io.slot_rx <> io.pcie_rx
  pcie.io.slot_tx <> io.pcie_tx
  pcie.io.slot_clk <> io.pcie_refclk
  pcie.io.slot_rst_n <> io.pcie_reset_n
  pcie.io.drp_clk <> io.lane_clk
  pcie.io.status <> io.status.pcie
  pcie.io.commands.cfg_space_pop <> io.commands.cfg_read_pop
  pcie.io.commands.write_address_set <> io.commands.pcie_write_address_set
  pcie.io.dmaBus >> io.dma_bus
  pcie.io.control <> io.control.pcie
  new ClockingArea(pcie.cdPcie) {
    // Serve TX queue, block RX
    val device = BlackHoleDevice(pcie.queueBits, pcie.reassemblyPosBits, 1)
    device.io.msg_complete >> pcie.io.msg_complete
    device.io.msg_queues_ready := pcie.io.msq_queues_ready
    device.io.msg_info_req >> pcie.io.msg_info_req
    device.io.msg_info_rsp << pcie.io.msg_info_rsp
    device.io.msg_read_req >> pcie.io.msg_read_req
    device.io.msg_read_rsp << pcie.io.msg_read_rsp
    device.io.msg_write >> pcie.io.msg_write
  }

  // Mux DRP bus
  val drpPorts = nicPort.io.drp ++ pcie.io.drp
  val eyeCmd = nicPort.io.commands.eye_poll.asBools ++ pcie.io.commands.eye_poll.asBools
  val eyeDone = nicPort.io.done.eye_poll.asBools ++ pcie.io.done.eye_poll.asBools
  val drpNativePorts = Vec.fill(drpPorts.length)(new Wishbone(io.drp_bus.config))
  for (i <- 0 until drpPorts.length) {
    val adapter = WishboneAdapter(drpNativePorts(i), drpPorts(i), true, true, false)
  }
  val mappings = drpNativePorts.zipWithIndex.map({
      case (drp, i) => {
        (drp, MaskMapping(i * 0x400, 0x3c00))
      }
    })
  val drp = WishboneDecoder(
    io.drp_bus,
    mappings
  )

  for (i <- 0 until eyeCmd.length) {
    eyeCmd(i) <> io.commands.eye_poll(i)
    eyeDone(i) <> io.done.eye_poll(i)
  }

  noIoPrefix()
}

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
