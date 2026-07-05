package spinalhdl

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class DRPRequest(addr_width: Int, data_width: Int) extends Bundle {
  val we = Bool()
  val addr = UInt(addr_width bits)
  val data = Bits(data_width bits)
}

// Bridges between a Wishbone bus (in the default clock domain) and
// a DRP bus (in cdDrp), with optional capability to continuously
// poll one address when Wishbone is idle.
case class DrpBridge(cdDrp: ClockDomain, addrWidth: Int, dataWidth: Int) extends Component {
  val io = new Bundle {
    // Wishbone bus over which the address space is exposed
    val wishbone = slave(bus.wishbone.Wishbone(addrWidth, dataWidth))

    // DRP interface of the component
    val drprdy = in port Bool()
    val drpen = out port Bool()
    val drpwe = out port Bool()
    val drpaddr = out port UInt(addrWidth bits)
    val drpdo = in port Bits(dataWidth bits)
    val drpdi = out port Bits(dataWidth bits)

    // Address to poll while Wishbone is idle
    val poll_addr = in port UInt(addrWidth bits)
    // Enables polling logic
    val poll_active = in port Bool()
    // Asserted for one cycle when `wishbone.DAT_MISO` holds a polling output
    val poll_valid = out port Bool()
  }

  val drpReq = StreamCCByToggle(DRPRequest(10, 16), this.clockDomain, cdDrp)
  val drpRsp = StreamCCByToggle(Bits(16 bits), cdDrp, this.clockDomain)

  val drp = new ClockingArea(cdDrp) {
    // Ensure there is only one request in flight at a time.
    // drpReq can only get a transfer if this is false, and it
    // will remain true until drpRsp gets a transfer.
    val ongoing = Reg(
      Bool
    ) init False setWhen (drpReq.io.output.fire) clearWhen (drpRsp.io.input.fire)

    // Stream requests into DRP
    drpReq.io.output.ready := !ongoing
    io.drpen := drpReq.io.output.fire
    io.drpaddr := drpReq.io.output.payload.addr
    io.drpdi := drpReq.io.output.payload.data
    io.drpwe := drpReq.io.output.payload.we

    // Stream responses out of DRP
    // NOTE: drprdy_out is only asserted for one cycle, so this assumes that
    // drpRsp never overflows (which should be the case here since there's
    // only ever zero or one request in flight).
    drpRsp.io.input.payload := io.drpdo
    drpRsp.io.input.valid := io.drprdy
  }

  val drp_sys = new Area {
    val wishbone_active = io.wishbone.CYC && io.wishbone.STB
  
    val ongoing = Reg(Bool) init False setWhen (drpReq.io.input.fire) clearWhen (drpRsp.io.output.fire)
    val isWishbone = RegNextWhen(wishbone_active, drpReq.io.input.fire)

    // Pass through data
    when(wishbone_active) {
      drpReq.io.input.payload.addr := io.wishbone.ADR
      drpReq.io.input.payload.data := io.wishbone.DAT_MOSI
      drpReq.io.input.payload.we := io.wishbone.WE
    } otherwise {
      drpReq.io.input.payload.addr := io.poll_addr
      drpReq.io.input.payload.data := B(0)
      drpReq.io.input.payload.we := False
    }
    io.wishbone.DAT_MISO := drpRsp.io.output.payload

    // We're ready to send if there's no active operation and there is either Wishbone or polling activity
    drpReq.io.input.valid := !ongoing && (wishbone_active || io.poll_active)

    // We're ready to receive if there's an active operation
    drpRsp.io.output.ready := ongoing
    io.wishbone.ACK := isWishbone && drpRsp.io.output.fire
    io.poll_valid := !isWishbone && drpRsp.io.output.fire
  }
}
