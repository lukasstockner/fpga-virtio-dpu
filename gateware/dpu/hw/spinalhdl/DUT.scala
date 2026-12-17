package spinalhdl

import spinalhdl.pcie._
import spinalhdl.nicport._

import spinal.core._
import spinal.lib._

case class DUT() extends Component {
  val io = new Bundle {
    val lane_clk = in port Bool() // 100Mhz! Re-config GTY IP if changed!

    val pcie_reset_n = in port Bool()

    val status = out port Status()
    val counters = out port NICPortCounters()
    val control = in port Control()
    val commands = in port Commands()
    val done = out port Done()
  }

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
  pcie.io.control <> io.control.pcie

  pcie.io.soc_bus.ADR := 0
  pcie.io.soc_bus.CYC := False
  pcie.io.soc_bus.STB := False
  pcie.io.soc_bus.DAT_MOSI := 0
  pcie.io.soc_bus.WE := False

  pcie.io.dmaBus.aw.ready := True
  pcie.io.dmaBus.w.ready := True
  pcie.io.dmaBus.b.payload.assignDontCare()
  pcie.io.dmaBus.b.valid := Reg(Bool) init False setWhen(pcie.io.dmaBus.w.fire) clearWhen(pcie.io.dmaBus.b.fire)
  pcie.io.dmaBus.ar.ready := True
  pcie.io.dmaBus.r.payload.assignDontCare()
  pcie.io.dmaBus.r.valid := False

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

  new ClockingArea(pcie.cdPcie) {
    val device = VirtioNetDevice(pcieSettings)
    device.io.complete_cmd >> pcie.io.vio_complete_cmd
    device.io.queue_ready := pcie.io.vio_queue_ready
    device.io.message_req >> pcie.io.vio_message_req
    device.io.message_rsp << pcie.io.vio_message_rsp
    device.io.read_req >> pcie.io.vio_read_req
    device.io.read_rsp << pcie.io.vio_read_rsp
    device.io.write_cmd >> pcie.io.vio_write_cmd
    device.io.packets_rx.zip(rxPacketBuffer).foreach{case (dev, buf) => dev << buf.io.output}
    device.io.packets_tx >> txPacketBuffer.io.input
  }
}

object FullDUT extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim/full",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(DUT())
}
