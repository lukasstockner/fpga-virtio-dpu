package spinalhdl

import spinalhdl.pcie._
import spinalhdl.nicport._
import spinalhdl.WishboneUtils._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping
import spinal.lib.bus.misc.OrMapping
import spinal.lib.bus.amba4.axilite._
import spinal.core.internals.PhaseDeviceHandler
import spinal.core.internals.PhaseDeviceDefault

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
  val pcie = PCIeCommands()
}

case class Done() extends Bundle {
  val nic = NICPortDone()
}

case class DPU() extends Component {
  val io = new Bundle {
    val soc_bus = slave(new bus.wishbone.Wishbone(WishboneConfig(16, 32, 4)))
    val lane_clk = in port Bool() // 100Mhz! Re-config GTY and PCIE IP if changed!

    val qsfp_refclk = in port DiffPair()
    val qsfp_rx = in port Vec.fill(4)(DiffPair())
    val qsfp_tx = out port Vec.fill(4)(DiffPair())

    val pcie_refclk = in port DiffPair()
    val pcie_rx = in port Vec.fill(4)(DiffPair())
    val pcie_tx = out port Vec.fill(4)(DiffPair())
    val pcie_reset_n = in port Bool()

    val dma_bus = master(AxiLite4SpecRenamer(AxiLite4(32, 32)))

    val status = out port Status()
    val counters = out port NICPortCounters()
    val control = in port Control()
    val commands = in port Commands()
    val done = out port Done()
  }

  val dmaMux = new AxiLite4Mux(io.dma_bus.config, 2, 8)
  dmaMux.io.s >> io.dma_bus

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

  val pcieSettings = Settings(16, 8, 16384, 4, 8, 2048, 4, 16, 16, 8, "virtnet.rom")
  val pcie = new PcieSystem(true, true, pcieSettings);
  pcie.io.slot_rx <> io.pcie_rx
  pcie.io.slot_tx <> io.pcie_tx
  pcie.io.slot_clk <> io.pcie_refclk
  pcie.io.slot_rst_n <> io.pcie_reset_n
  pcie.io.free_clk <> io.lane_clk
  pcie.io.status <> io.status.pcie
  pcie.io.commands <> io.commands.pcie
  pcie.io.dmaBus >> dmaMux.io.m(0)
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

  val cdSys = this.clockDomain
  val dma_device_bus = new Wishbone(io.soc_bus.config)
  new ClockingArea(pcie.cdPcie) {
    val netDevice = VirtioNetDevice(pcieSettings)
    netDevice.io.queue_ready := pcie.io.vio_queue_ready & B"16'b1111111100111111"
    netDevice.io.packets_rx.zip(rxPacketBuffer).foreach{case (dev, buf) => dev << buf.io.output}
    netDevice.io.packets_tx >> txPacketBuffer.io.input

    val dmaDevice = DmaDevice(pcieSettings)
    dmaDevice.io.soc_bus << dma_device_bus.cc(cdSys, pcie.cdPcie)
    dmaDevice.io.queue_ready := pcie.io.vio_queue_ready & B"16'b0000000011000000"

    val message_mux = ReqRspMultiplex(pcie.io.vio_message_req, pcie.io.vio_message_rsp, 2, StreamPipe.FULL)
    message_mux.connect(List((netDevice.io.message_req, netDevice.io.message_rsp), (dmaDevice.io.message_req, dmaDevice.io.message_rsp)))

    val read_mux = ReqRspMultiplex.fragmentRsp(pcie.io.vio_read_req, pcie.io.vio_read_rsp, 2, StreamPipe.FULL)
    read_mux.connect(List((netDevice.io.read_req, netDevice.io.read_rsp), (dmaDevice.io.read_req, dmaDevice.io.read_rsp)))

    val write_mux = StreamArbiterFactory.roundRobin.fragmentLock.buildOn(netDevice.io.write_cmd, dmaDevice.io.write_cmd)
    write_mux.io.output >/-> pcie.io.vio_write_cmd

    val complete_mux = StreamArbiterFactory.roundRobin.transactionLock.buildOn(netDevice.io.complete_cmd, dmaDevice.io.complete_cmd)
    complete_mux.io.output >/-> pcie.io.vio_complete_cmd

    val cc = AxiLite4CC(dmaDevice.io.dma_bus.config, pcie.cdPcie, cdSys)
    cc.io.m << dmaDevice.io.dma_bus
    cc.io.s >> dmaMux.io.m(1)
  }

  // Mux Wishbone bus
  val mappings = nicPort.io.drp.zipWithIndex.map({
      case (drp, i) => {
        (drp, MaskMapping(i * 0x400, 0xfc00))
      }
    }).toList :+
    (pcie.io.soc_bus, OrMapping(List(MaskMapping(0x1000, 0xf000), MaskMapping(0x4000, 0xc000)))) :+
    (dma_device_bus, MaskMapping(0x8000, 0xf000))
  WishboneDecoder(
    io.soc_bus,
    mappings
  )

  noIoPrefix()
}

object PhaseKeep extends PhaseKeep
class PhaseKeep extends PhaseDeviceDefault{
  override def onCrossClockMaxDelay(config: SpinalConfig, sources: Iterable[BaseType], target: BaseType) = {
    sources.foreach(_.addAttribute(KeepAttribute.keep))
    target.addAttribute(KeepAttribute.keep)
  }
}

object BuildTopLevel extends App {
  def addTags(c: Component) = {
    c.walkComponents(cc => {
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
    genLineComments = true,
    device = Device.XILINX,
    devicePhaseHandler = PhaseKeep,
  ).addStandardMemBlackboxing(blackboxAllWhatsYouCan)

  val report = config.generateVerilog(addTags(DPU()))
  val extractor = new TimingExtractorXdcCustom
  TimingExtractorCustom(report, extractor)
  extractor.close()
}
