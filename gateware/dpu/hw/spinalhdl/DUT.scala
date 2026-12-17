package spinalhdl

import spinalhdl.pcie._
import spinalhdl.nicport._
import spinalhdl.WishboneUtils._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.amba4.axilite._
import spinal.lib.bus.misc.MaskMapping
import spinal.lib.bus.misc.OrMapping

case class DUT() extends Component {
  val io = new Bundle {
    val soc_bus = slave(new bus.wishbone.Wishbone(WishboneConfig(16, 32, 4)))

    val dma_bus = master(AxiLite4SpecRenamer(AxiLite4(32, 32)))

    val lane_clk = in port Bool() // 100Mhz! Re-config GTY IP if changed!

    val pcie_reset_n = in port Bool()

    val status = out port Status()
    val counters = out port NICPortCounters()
    val control = in port Control()
    val commands = in port Commands()
    val done = out port Done()
  }

  val dmaMux = new AxiLite4Mux(io.dma_bus.config, 2, 8)
  dmaMux.io.s >> io.dma_bus

  val nicPort = new NICPort(false, false, 7 bits)
  nicPort.io.lane_clk <> io.lane_clk
  nicPort.io.status <> io.status.nic
  nicPort.io.counters <> io.counters
  nicPort.io.control <> io.control.nic
  nicPort.io.commands <> io.commands.nic
  nicPort.io.done <> io.done.nic

  val pcieSettings = Settings(16, 8, 16384, 8, 8, 64, 4, 8, 16, 8, "")
  val pcie = new PcieSystem(true, false, pcieSettings)
  pcie.io.free_clk <> io.lane_clk
  pcie.io.slot_rst_n <> io.pcie_reset_n
  pcie.io.status <> io.status.pcie
  pcie.io.commands <> io.commands.pcie
  pcie.io.dmaBus >> dmaMux.io.m(0)
  pcie.io.control <> io.control.pcie

  val rxPacketBuffer = List(PacketBuffer(nicPort.cdTx, pcie.cdPcie), PacketBuffer(nicPort.cdTx, pcie.cdPcie), PacketBuffer(nicPort.cdTx, pcie.cdPcie))
  nicPort.cdTx {
    rxPacketBuffer.foreach(_.io.input.payload := nicPort.io.packets_rx.payload)
    val portByte = nicPort.io.packets_rx.payload.fragment.data(7 downto 0).asUInt

    val forwardToCur = (0 to 2).map(U(_) === portByte).asBits()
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
    write_mux.io.output >> pcie.io.vio_write_cmd

    val complete_mux = StreamArbiterFactory.roundRobin.transactionLock.buildOn(netDevice.io.complete_cmd, dmaDevice.io.complete_cmd)
    complete_mux.io.output >> pcie.io.vio_complete_cmd

    val cc = AxiLite4CC(dmaDevice.io.dma_bus.config, pcie.cdPcie, cdSys)
    cc.io.m << dmaDevice.io.dma_bus
    cc.io.s >> dmaMux.io.m(1)
  }

  // Mux Wishbone bus
  val mappings = List(
    (pcie.io.soc_bus, OrMapping(List(MaskMapping(0x1000, 0xf000), MaskMapping(0x4000, 0xc000)))),
    (dma_device_bus, MaskMapping(0x8000, 0xf000)),
  )
  WishboneDecoder(
    io.soc_bus,
    mappings
  )
}

object FullDUT extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim/full",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(DUT())
}
