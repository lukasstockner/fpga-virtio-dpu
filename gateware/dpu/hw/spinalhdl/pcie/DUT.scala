package spinalhdl.pcie

import spinalhdl._

import spinal.core._
import spinal.core.SpinalConfig

case class DUT() extends Component {
  val io = new Bundle {
    val slot_clk = in port DiffPair()
    val slot_rst_n = in port Bool()
  }

  val settings = Settings(2, 1, 16384, 8, 8, 64, 4, 2, 16, 8, "")

  val pcie = PcieSystem(false, false, settings)
  new ClockingArea(pcie.cdPcie) {
    val device = DummyDevice(settings)
    device.io.complete_cmd >> pcie.io.vio_complete_cmd
    device.io.queue_ready := pcie.io.vio_queue_ready
    device.io.message_req >> pcie.io.vio_message_req
    device.io.message_rsp << pcie.io.vio_message_rsp
    device.io.read_req >> pcie.io.vio_read_req
    device.io.read_rsp << pcie.io.vio_read_rsp
    device.io.write_cmd >> pcie.io.vio_write_cmd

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
