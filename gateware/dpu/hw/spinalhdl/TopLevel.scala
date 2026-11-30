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
  val nic = NICPortCommands()
  val pcie_write_address_set = Bool()
}

case class Done() extends Bundle {
  val nic = NICPortDone()
}

case class DPU() extends Component {
  val io = new Bundle {
    val drp_bus = slave(bus.wishbone.Wishbone(30, 32))
    val lane_clk = in port Bool() // 100Mhz! Re-config GTY and PCIE IP if changed!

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

  val nicPort = new NICPort(true, true, 14 bits)
  nicPort.io.qsfp_refclk <> io.qsfp_refclk
  nicPort.io.qsfp_rx <> io.qsfp_rx
  nicPort.io.qsfp_tx <> io.qsfp_tx
  nicPort.io.lane_clk <> io.lane_clk
  nicPort.io.status <> io.status.nic
  nicPort.io.counters <> io.counters
  nicPort.io.control <> io.control.nic
  nicPort.io.commands <> io.commands.nic
  nicPort.io.done <> io.done.nic

  val pcieSettings = Settings(16, 8, 16384, 8, 8, 2048, 4, 8, 16, 8, "virtnet.rom")
  val pcie = new PcieSystem(true, true, pcieSettings);
  pcie.io.slot_rx <> io.pcie_rx
  pcie.io.slot_tx <> io.pcie_tx
  pcie.io.slot_clk <> io.pcie_refclk
  pcie.io.slot_rst_n <> io.pcie_reset_n
  pcie.io.free_clk <> io.lane_clk
  pcie.io.status <> io.status.pcie
  pcie.io.commands.write_address_set <> io.commands.pcie_write_address_set
  pcie.io.dmaBus >> io.dma_bus
  pcie.io.control <> io.control.pcie

  val rxPacketBuffer = List(PacketBuffer(nicPort.cdTx, pcie.cdPcie), PacketBuffer(nicPort.cdTx, pcie.cdPcie), PacketBuffer(nicPort.cdTx, pcie.cdPcie))
  nicPort.cdTx {
    rxPacketBuffer.foreach(_.io.input.payload := nicPort.io.packets_rx.payload)
    val multicastBit = nicPort.io.packets_rx.payload.fragment.data(0)
    val lastDstMacOctet = nicPort.io.packets_rx.payload.fragment.data(47 downto 40).asUInt

    val forwardToCur = (0 to 2).map(U(_) === lastDstMacOctet || multicastBit).asBits()
    val forwardToReg = RegNextWhen(forwardToCur, nicPort.io.packets_rx.firstFire)

    val forwardTo = Mux(nicPort.io.packets_rx.first, forwardToCur, forwardToReg)
    rxPacketBuffer.zipWithIndex.foreach{case (buf, idx) => buf.io.input.valid := nicPort.io.packets_rx.valid && forwardTo(idx)}
  }

  val txPacketBuffer = TXPacketBuffer(pcie.cdPcie, nicPort.cdTx)
  nicPort.io.packets_tx << txPacketBuffer.io.output
  nicPort.io.packets_tx_frontpad := U(12)

  new ClockingArea(pcie.cdPcie) {
    val device = VirtioNetDevice(pcieSettings)
    device.io.msg_complete >> pcie.io.msg_complete
    device.io.msg_queues_ready := pcie.io.msq_queues_ready
    device.io.msg_info_req >> pcie.io.msg_info_req
    device.io.msg_info_rsp << pcie.io.msg_info_rsp
    device.io.msg_read_req >> pcie.io.msg_read_req
    device.io.msg_read_rsp << pcie.io.msg_read_rsp
    device.io.msg_write >> pcie.io.msg_write
    device.io.packets_rx.zip(rxPacketBuffer).foreach{case (dev, buf) => dev << buf.io.output}
    device.io.packets_tx >> txPacketBuffer.io.input
  }

  // Mux DRP bus
  val drpPorts = nicPort.io.drp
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

  noIoPrefix()
}

object BuildTopLevel extends App {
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
  ).addStandardMemBlackboxing(blackboxAllWhatsYouCan)

  val report = config.generateVerilog(addTags(DPU()))
  val extractor = new TimingExtractorXdcCustom
  TimingExtractorCustom(report, extractor)
  extractor.close()
}
