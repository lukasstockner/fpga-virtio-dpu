package spinalhdl.pcie

import spinalhdl._

import spinal.core._
import spinal.core.SpinalConfig

case class DUT() extends Component {
  val io = new Bundle {
    val slot_clk = in port DiffPair()
    val slot_rst_n = in port Bool()
  }

  val pcie = PcieSystem(false, false, false, false, 1 bits, 16384, 8)
  new ClockingArea(pcie.cdPcie) {
    val device = DummyDevice(pcie.queueBits, pcie.reassemblyPosBits)
    device.io.msg_complete >> pcie.io.msg_complete
    device.io.msg_queues_ready := pcie.io.msq_queues_ready
    device.io.msg_info_req >> pcie.io.msg_info_req
    device.io.msg_info_rsp << pcie.io.msg_info_rsp
    device.io.msg_read_req >> pcie.io.msg_read_req
    device.io.msg_read_rsp << pcie.io.msg_read_rsp
    device.io.msg_write >> pcie.io.msg_write

    pcie.io.slot_clk <> io.slot_clk
    pcie.io.slot_rst_n <> io.slot_rst_n
  }
}

object PcieDUT extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim/pcie",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(DUT())
}
