package spinalhdl.pcie

import spinalhdl._
import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axilite._
import spinal.lib.bus.amba4.axis._

case class PCIeControl() extends Bundle {
  val write_address = UInt(32 bits)
  val write_address_end = UInt(32 bits)
}

case class PCIeCommands() extends Bundle {
  val write_address_set = Bool()
}

case class PCIeControllerStatus() extends Bundle {
  val user_lnk_up = Bool()
  val phy_rdy_out = Bool()
  val cfg_phy_link_down = Bool()
  val cfg_phy_link_status = Bits(2 bits)
  val cfg_negotiated_width = Bits(3 bits)
  val cfg_current_speed = Bits(2 bits)
  val cfg_max_payload = Bits(2 bits)
  val cfg_max_read_req = Bits(3 bits)
  val cfg_link_power_state = Bits(2 bits)
  val cfg_err_cor_out = Bool()
  val cfg_err_nonfatal_out = Bool()
  val cfg_err_fatal_out = Bool()
  val cfg_local_error_out = Bits(5 bits)
  val cfg_ltssm_state = Bits(6 bits)
  val cfg_rx_pm_state = Bits(2 bits)
  val cfg_tx_pm_state = Bits(2 bits)
  val cfg_rcb_status = Bits(4 bits)
  val cfg_bus_number = Bits(8 bits)
}

case class PCIeStatus() extends Bundle {
  val controller = PCIeControllerStatus()

  val write_address = UInt(32 bits)

  val sniffer_overflow = Bool()
}

// The entire PCIe subsystem.
// Default clock domain is cdSys, and the component defines an additional
// clock domain for the PCIe user logic.
case class PcieSystem(with_sniffer: Boolean, with_phy: Boolean, queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
  val reassemblyPosBits = BigInt(reassemblyBytes).bitLength bits
  val io = new Bundle {
    val slot_rx = with_phy generate (in port Vec.fill(4)(DiffPair()))
    val slot_tx = with_phy generate (out port Vec.fill(4)(DiffPair()))
    val slot_clk = with_phy generate (in port DiffPair())
    val slot_rst_n = in port Bool()

    val free_clk = in port Bool() // 100Mhz!

    val dmaBus = with_sniffer generate master(AxiLite4WriteOnly(AxiLite4Config(32, 32)))

    val status = out port PCIeStatus()
    val control = in port PCIeControl()
    val commands = in port PCIeCommands()

    val msq_queues_ready = out port Bits(1 << queueBits.value bits)
    val msg_complete = slave Stream (MessageCompleteReq(queueBits))

    // Channel to read message data
    val msg_read_req = slave Stream (MessageReadReq(reassemblyPosBits))
    val msg_read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val msg_write = slave Stream(Fragment(MessageWriteReq(queueBits)))

    // Channel to resolve queue numbers to message info
    val msg_info_req = slave Flow(UInt(queueBits))
    val msg_info_rsp = master Stream(MessageInfo(reassemblyPosBits))
  }

  val cdPcie = ClockDomain.internal("pcie")

  val ip = cdPcie(new PCIE4C())

  ip.io.pcie_cq.np_req := B"2'b01"

  ip.io.cfg.dsn := B"64'b0"
  ip.io.cfg.config_space_enable := True
  ip.io.cfg.ds_port_number := B"8'b0"
  ip.io.cfg.ds_bus_number := B"8'b0"
  ip.io.cfg.ds_device_number := B"5'b0"
  ip.io.cfg.err_cor_in := False
  ip.io.cfg.err_uncor_in := False
  ip.io.cfg.hot_reset_in := False
  ip.io.cfg.link_training_enable := True
  ip.io.cfg.power_state_change_ack := False
  ip.io.cfg.req_pm_transition_l23_ready := False
  val vfFLR = new ClockingArea(cdPcie) {
    val vf = Counter(252).freeRun()
    ip.io.cfg.vf_flr_func_num := vf.value + 4
    ip.io.cfg.vf_flr_done := ip.io.cfg.vf_flr_in_process(vf.value)
  }

  ip.io.cfg_interrupt.int := B"4'b0"
  ip.io.cfg_interrupt.pending := B"4'b0"
  ip.io.cfg_interrupt.msi.function_number := B"8'b0"
  ip.io.cfg_interrupt.msix.data := B"32'b0"
  ip.io.cfg_interrupt.msix.address := B"64'b0"
  ip.io.cfg_interrupt.msix.int := False
  ip.io.cfg_interrupt.msix.vec_pending := B"2'b0"

  // Connect signals
  ip.io.sys_reset := io.slot_rst_n
  if (with_phy) {
    for (i <- 0 until 4) {
      ip.io.pci_exp_rxn(i) := io.slot_rx(i).n
      ip.io.pci_exp_rxp(i) := io.slot_rx(i).p
      io.slot_tx(i).n := ip.io.pci_exp_txn(i)
      io.slot_tx(i).p := ip.io.pci_exp_txp(i)
    }
  } else {
    ip.io.pci_exp_rxn := B(0)
    ip.io.pci_exp_rxp := B(0)
  }

  // Buffer incoming PCIe clock
  if (with_phy) {
    val pcieClockBuffer = IBUFDS_GTE4(0, 0)
    pcieClockBuffer.io.I := io.slot_clk.p
    pcieClockBuffer.io.IB := io.slot_clk.n
    pcieClockBuffer.io.CEB := False
    ip.io.sys_clk := pcieClockBuffer.io.ODIV2
    ip.io.sys_clk_gt := pcieClockBuffer.io.O
  } else {
    ip.io.sys_clk := False
    ip.io.sys_clk_gt := False
  }

  // Connect clock domains
  cdPcie.clock := ip.io.user_clk
  cdPcie.reset := ResetCtrl.asyncAssertSyncDeassert(ip.io.user_reset || ip.io.cfg.flr_in_process(0), cdPcie)
  ip.io.cfg.flr_done := ip.io.cfg.flr_in_process
  ip.io.free_run_clock := io.free_clk

  // Connect AXI-Stream
  val cqBus = ip.io.m_axis_cq.toTLP()
  val ccBus = ip.io.s_axis_cc.toTLP()
  val rqBus = ip.io.s_axis_rq.toTLP()
  val rcBus = ip.io.m_axis_rc.toTLP()

  if (with_sniffer) {
    val sniffer = PcieSniffer(cdPcie)
    cdPcie({
      sniffer.io.cq <-< cqBus.asFlow
      sniffer.io.cc <-< ccBus.asFlow
      sniffer.io.rq <-< rqBus.asFlow
      sniffer.io.rc <-< rcBus.asFlow
    })
    sniffer.io.dmaBus >> io.dmaBus
    io.status.write_address := sniffer.io.writeAddress
    io.status.sniffer_overflow := sniffer.io.overflow
    sniffer.io.writeAddressEnd := io.control.write_address_end
    sniffer.io.writeAddressSet.payload := io.control.write_address
    sniffer.io.writeAddressSet.valid := io.commands.write_address_set
  } else {
    io.status.write_address := U(0)
    io.status.sniffer_overflow := False
  }

  // Config space
  val config = new ClockingArea(cdPcie) {
    val space = PcieConfigSpace()
    space.io.cfg_mgmt <> ip.io.cfg_mgmt

    val addr = Flow(ConfigSpaceAddress())
    addr.payload.reg := ip.io.cfg_ext.register_number
    addr.payload.func := ip.io.cfg_ext.function_number
    addr.valid := ip.io.cfg_ext.read_received
    // Queue read requests until PcieConfigSpace can process them
    // (might be waiting for a cfg_mgmt write to finish).
    // Ignore addr.ready here, we can't have more than one request in flight.
    space.io.addr << addr.toStream.queue(1)

    ip.io.cfg_ext.read_data := space.io.value.payload
    ip.io.cfg_ext.read_data_valid := space.io.value.valid
  }

  // Virtio
  cdPcie({
    val bar = PcieBasicBars()
    bar.io.req << cqBus
    bar.io.rsp >> ccBus

    val config = VirtioConfig(queueBits, 1 << queueBits.value, 8)
    bar.io.bus <> config.io.bus

    val queues = VirtioQueueHandler(queueBits, reassemblyBytes, descPerMessage)
    queues.io.req >-> rqBus
    queues.io.rsp <-< rcBus
    queues.io.msix_req << config.io.req
    queues.io.msix_trigger >> config.io.msix_trigger

    queues.io.queue_info_req >> config.io.queue_info_req
    queues.io.queue_info_rsp << config.io.queue_info_rsp
    queues.io.queue_enable := config.io.queue_enable

    queues.io.queue_kick << config.io.queue_kick

    queues.io.message_read_req << io.msg_read_req
    queues.io.message_read_rsp >> io.msg_read_rsp
    queues.io.message_write << io.msg_write
    queues.io.info_req << io.msg_info_req
    queues.io.info_rsp >> io.msg_info_rsp
    io.msq_queues_ready := queues.io.queue_ready
    queues.io.queue_complete << io.msg_complete
  })

  // Connect status
  val status = PCIeControllerStatus()
  io.status.controller := BufferCC.withTag(status)
  cdPcie {
    status.user_lnk_up := RegNext(ip.io.user_lnk_up)
    status.phy_rdy_out := RegNext(ip.io.phy_rdy_out)
    status.cfg_phy_link_down := RegNext(ip.io.cfg.phy_link_down)
    status.cfg_phy_link_status := RegNext(ip.io.cfg.phy_link_status)
    status.cfg_negotiated_width := RegNext(ip.io.cfg.negotiated_width)
    status.cfg_current_speed := RegNext(ip.io.cfg.current_speed)
    status.cfg_max_payload := RegNext(ip.io.cfg.max_payload)
    status.cfg_max_read_req := RegNext(ip.io.cfg.max_read_req)
    status.cfg_link_power_state := RegNext(ip.io.cfg.link_power_state)
    status.cfg_err_cor_out := Reg(Bool) init False setWhen(ip.io.cfg.err_cor_out)
    status.cfg_err_nonfatal_out := Reg(Bool) init False setWhen(ip.io.cfg.err_nonfatal_out)
    status.cfg_err_fatal_out := Reg(Bool) init False setWhen(ip.io.cfg.err_fatal_out)
    status.cfg_local_error_out := RegNextWhen(ip.io.cfg.local_error_out, ip.io.cfg.local_error_valid, B(0))
    status.cfg_ltssm_state := RegNext(ip.io.cfg.ltssm_state)
    status.cfg_rx_pm_state := RegNext(ip.io.cfg.rx_pm_state)
    status.cfg_tx_pm_state := RegNext(ip.io.cfg.tx_pm_state)
    status.cfg_rcb_status := RegNext(ip.io.cfg.rcb_status)
    status.cfg_bus_number := RegNext(ip.io.cfg.bus_number)
  }
}
