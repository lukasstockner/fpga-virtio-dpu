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
  val eye_poll = Bits(4 bits)
  val cfg_space_pop = Bool()
  val write_address_set = Bool()
}

case class PCIeDone() extends Bundle {
  val eye_poll = Bits(4 bits)
}

case class PCIeStatus() extends Bundle {
  val user_lnk_up = Bool()
  val phy_rdy_out = Bool()
  val m_axis_cq_tvalid = Bool()
  val pcie_cq_np_req_count = Bits(6 bits)
  val m_axis_rc_tvalid = Bool()
  val cfg_phy_link_down = Bool()
  val cfg_phy_link_status = Bits(2 bits)
  val cfg_negotiated_width = Bits(3 bits)
  val cfg_current_speed = Bits(2 bits)
  val cfg_max_payload = Bits(2 bits)
  val cfg_max_read_req = Bits(3 bits)
  val cfg_function_status = Bits(16 bits)
  val cfg_function_power_state = Bits(12 bits)
  val cfg_link_power_state = Bits(2 bits)
  val cfg_err_cor_out = Bool()
  val cfg_err_nonfatal_out = Bool()
  val cfg_err_fatal_out = Bool()
  val cfg_local_error_valid = Bool()
  val cfg_local_error_out = Bits(5 bits)
  val cfg_ltssm_state = Bits(6 bits)
  val cfg_rx_pm_state = Bits(2 bits)
  val cfg_tx_pm_state = Bits(2 bits)
  val cfg_rcb_status = Bits(4 bits)
  val cfg_obff_enable = Bits(2 bits)
  val cfg_pl_status_change = Bool()
  val cfg_tph_requester_enable = Bits(4 bits)
  val cfg_tph_st_mode = Bits(12 bits)
  val cfg_fc_ph = Bits(8 bits)
  val cfg_fc_pd = Bits(12 bits)
  val cfg_fc_nph = Bits(8 bits)
  val cfg_fc_npd = Bits(12 bits)
  val cfg_fc_cplh = Bits(8 bits)
  val cfg_fc_cpld = Bits(12 bits)
  val pcie_tfc_nph_av = Bits(4 bits)
  val pcie_tfc_npd_av = Bits(4 bits)
  val cfg_bus_number = Bits(8 bits)
  val cfg_flr_in_process = Bits(4 bits)
  val cfg_hot_reset_out = Bool()
  val cfg_power_state_change_interrupt = Bool()
  val cfg_interrupt_sent = Bool()
  val cfg_interrupt_msi_sent = Bool()
  val cfg_interrupt_msi_fail = Bool()
  val cfg_interrupt_msix_enable = Bits(4 bits)
  val cfg_interrupt_msix_mask = Bits(4 bits)
  val cfg_interrupt_msix_vec_pending_status = Bool()
  val cfg_vf_status = Bits(4 bits)
  val cfg_vf_power_state = Bits(6 bits)
  val cfg_vf_tph_requester_enable = Bits(2 bits)
  val cfg_vf_tph_st_mode = Bits(6 bits)
  val cfg_vf_flr_in_process = Bits(2 bits)
  val cfg_interrupt_msix_vf_enable = Bits(2 bits)
  val cfg_interrupt_msix_vf_mask = Bits(2 bits)

  val cfg_space_read = UInt(10 bits)
  val cfg_space_valid = Bool()

  val write_address = UInt(32 bits)
}

// The entire PCIe subsystem.
// Default clock domain is cdSys, and the component defines two additional
// clock domains (for the PCIe user logic and for DRP, respectively).
case class PcieSystem(with_ila: Boolean, with_drp: Boolean, with_sniffer: Boolean, with_phy: Boolean, queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
  val reassemblyPosBits = BigInt(reassemblyBytes).bitLength bits
  val io = new Bundle {
    val slot_rx = with_phy generate (in port Vec.fill(4)(DiffPair()))
    val slot_tx = with_phy generate (out port Vec.fill(4)(DiffPair()))
    val slot_clk = in port DiffPair()
    val slot_rst_n = in port Bool()

    val drp_clk = with_drp generate (in port Bool()) // 100Mhz!
    val drp = with_drp generate (Vec.fill(5)(slave(bus.wishbone.Wishbone(10, 16))))

    val dmaBus = with_sniffer generate master(AxiLite4WriteOnly(AxiLite4Config(32, 32)))

    val status = out port PCIeStatus()
    val control = in port PCIeControl()
    val commands = in port PCIeCommands()
    val done = out port PCIeDone()

    val msq_queues_ready = out port Bits(1 << queueBits.value bits)
    val msg_complete = slave Stream (MessageCompleteReq(queueBits))

    // Channel to read message data
    val msg_read_req = slave Stream (MessageReadReq(reassemblyPosBits))
    val msg_read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val msg_write = slave Stream(Fragment(MessageWriteReq(queueBits)))

    // Channel to resolve queue numbers to message info
    val msg_info_req = slave Flow(UInt(queueBits))
    val msg_info_rsp = master Flow(MessageInfo(reassemblyPosBits))
  }

  val cdPcie = ClockDomain.internal("pcie")
  val cdDrp = if (with_drp) ClockDomain.internal("pcie_drp") else null

  val ip = cdPcie(new PCIE4C(cdDrp))

  ip.io.pcie_cq.np_req := B"2'b01"

  ip.io.cfg_fc.sel := B"3'b0"

  ip.io.cfg.dsn := B"64'b0"
  ip.io.cfg.config_space_enable := True
  ip.io.cfg.ds_port_number := B"8'b0"
  ip.io.cfg.ds_bus_number := B"8'b0"
  ip.io.cfg.ds_device_number := B"5'b0"
  ip.io.cfg.err_cor_in := False
  ip.io.cfg.err_uncor_in := False
  ip.io.cfg.flr_done := B"4'b0"
  ip.io.cfg.hot_reset_in := False
  ip.io.cfg.link_training_enable := True
  ip.io.cfg.power_state_change_ack := False
  ip.io.cfg.req_pm_transition_l23_ready := False
  ip.io.cfg.vf_flr_func_num := B"8'b0"
  ip.io.cfg.vf_flr_done := False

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
    ip.io.sys_clk := io.slot_clk.p
    ip.io.sys_clk_gt := io.slot_clk.p
  }

  // Connect clock domains
  cdPcie.clock := ip.io.user_clk
  cdPcie.reset := ip.io.user_reset

  if (with_drp) {
    cdDrp.clock := io.drp_clk
    cdDrp.reset := ResetCtrl.asyncAssertSyncDeassert(this.clockDomain.readResetWire, cdDrp)
    ip.io.free_run_clock := cdDrp.readClockWire

    // Connect DRP
    for (i <- 0 until 4) {
      val bridge = DrpBridge(cdDrp, 10, 16)
      bridge.io.wishbone <> io.drp(i)
      ip.io.ext_ch_gt.drpaddr.subdivideIn(10 bits)(i) := bridge.io.drpaddr.asBits
      ip.io.ext_ch_gt.drpdi.subdivideIn(16 bits)(i) := bridge.io.drpdi
      ip.io.ext_ch_gt.drpen(i) := bridge.io.drpen
      ip.io.ext_ch_gt.drpwe(i) := bridge.io.drpwe
      bridge.io.drpdo := ip.io.ext_ch_gt.drpdo.subdivideIn(16 bits)(i)
      bridge.io.drprdy := ip.io.ext_ch_gt.drprdy(i)

      bridge.io.poll_addr := U(0)
      bridge.io.poll_active := False
      io.done.eye_poll(i) := False
      // bridge.io.poll_active := io.commands.eye_poll(i)
      // bridge.io.poll_addr := U"10'x253"
      // // Check the eye state, pulse output if done
      // io.done.eye_poll(i) := bridge.io.poll_valid && bridge.io.wishbone.DAT_MISO(0)
    }
    val bridge = DrpBridge(cdDrp, 10, 16)
    bridge.io.wishbone <> io.drp(4)
    ip.io.drp.addr := bridge.io.drpaddr.asBits
    ip.io.drp.di := bridge.io.drpdi
    ip.io.drp.en := bridge.io.drpen
    ip.io.drp.we := bridge.io.drpwe
    ip.io.drp.clk := cdDrp.readClockWire
    bridge.io.drpdo := ip.io.drp._do
    bridge.io.drprdy := ip.io.drp.rdy
    bridge.io.poll_addr := U(0)
    bridge.io.poll_active := False
  } else {
    io.done.eye_poll := B(0)
  }

  // Connect AXI-Stream
  val cqBus = ip.io.m_axis_cq.toTLP()
  val ccBus = ip.io.s_axis_cc.toTLP()
  val rqBus = ip.io.s_axis_rq.toTLP()
  val rcBus = ip.io.m_axis_rc.toTLP()

  if (with_ila) {
    cdPcie({
      val ilaCQ = TLP_ILA(cqBus, "cq")
      val ilaCC = TLP_ILA(ccBus, "cc")
      val ilaRQ = TLP_ILA(rqBus, "rq")
      val ilaRC = TLP_ILA(rcBus, "rc")
    })
  }

  if (with_sniffer) {
    val sniffer = PcieSniffer(cdPcie)
    sniffer.io.cq << cqBus.asFlow
    sniffer.io.cc << ccBus.asFlow
    sniffer.io.rq << rqBus.asFlow
    sniffer.io.rc << rcBus.asFlow
    sniffer.io.dmaBus >> io.dmaBus
    io.status.write_address := sniffer.io.writeAddress
    sniffer.io.writeAddressEnd := io.control.write_address_end
    sniffer.io.writeAddressSet.payload := io.control.write_address
    sniffer.io.writeAddressSet.valid := io.commands.write_address_set
  } else {
    io.status.write_address := U(0)
  }

  // Ext space
  val extSpaceReads = StreamFifoCC(UInt(10 bits), 1024, cdPcie, this.clockDomain)
  extSpaceReads.io.push.payload := ip.io.cfg_ext.register_number.asUInt
  extSpaceReads.io.push.valid := ip.io.cfg_ext.read_received
  io.status.cfg_space_read := extSpaceReads.io.pop.payload
  io.status.cfg_space_valid := extSpaceReads.io.pop.valid
  extSpaceReads.io.pop.ready := io.commands.cfg_space_pop

  // Config space
  val config = new ClockingArea(cdPcie) {
    val space = PcieConfigSpace()
    space.io.cfg_mgmt <> ip.io.cfg_mgmt

    val addr = Flow(UInt(12 bits))
    addr.payload := ip.io.cfg_ext.register_number.asUInt << 2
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

    val config = VirtioConfig(1 bits, 2)
    bar.io.bus <> config.io.bus

    val queues = VirtioQueueHandler(queueBits, reassemblyBytes, descPerMessage)
    queues.io.req >> rqBus
    queues.io.rsp << rcBus
    queues.io.msix_req << config.io.req
    queues.io.msix_trigger >> config.io.msix_trigger

    queues.io.queue_info <> config.io.queue_info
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
  io.status.user_lnk_up := BufferCC.withTag(cdPcie(RegNext(ip.io.user_lnk_up)))
  io.status.phy_rdy_out := BufferCC.withTag(cdPcie(RegNext(ip.io.phy_rdy_out)))
  io.status.m_axis_cq_tvalid := BufferCC.withTag(cdPcie(RegNext(ip.io.m_axis_cq.tvalid)))
  io.status.pcie_cq_np_req_count := BufferCC.withTag(cdPcie(RegNext(ip.io.pcie_cq.np_req_count)))
  io.status.m_axis_rc_tvalid := BufferCC.withTag(cdPcie(RegNext(ip.io.m_axis_rc.tvalid)))
  io.status.cfg_phy_link_down := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.phy_link_down)))
  io.status.cfg_phy_link_status := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.phy_link_status)))
  io.status.cfg_negotiated_width := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.negotiated_width)))
  io.status.cfg_current_speed := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.current_speed)))
  io.status.cfg_max_payload := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.max_payload)))
  io.status.cfg_max_read_req := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.max_read_req)))
  io.status.cfg_function_status := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.function_status)))
  io.status.cfg_function_power_state := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.function_power_state)))
  io.status.cfg_link_power_state := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.link_power_state)))
  io.status.cfg_err_cor_out := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.err_cor_out)))
  io.status.cfg_err_nonfatal_out := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.err_nonfatal_out)))
  io.status.cfg_err_fatal_out := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.err_fatal_out)))
  io.status.cfg_local_error_valid := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.local_error_valid)))
  io.status.cfg_local_error_out := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.local_error_out)))
  io.status.cfg_ltssm_state := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.ltssm_state)))
  io.status.cfg_rx_pm_state := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.rx_pm_state)))
  io.status.cfg_tx_pm_state := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.tx_pm_state)))
  io.status.cfg_rcb_status := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.rcb_status)))
  io.status.cfg_obff_enable := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.obff_enable)))
  io.status.cfg_pl_status_change := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.pl_status_change)))
  io.status.cfg_tph_requester_enable := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.tph_requester_enable)))
  io.status.cfg_tph_st_mode := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.tph_st_mode)))
  io.status.cfg_fc_ph := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_fc.ph)))
  io.status.cfg_fc_pd := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_fc.pd)))
  io.status.cfg_fc_nph := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_fc.nph)))
  io.status.cfg_fc_npd := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_fc.npd)))
  io.status.cfg_fc_cplh := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_fc.cplh)))
  io.status.cfg_fc_cpld := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_fc.cpld)))
  io.status.pcie_tfc_nph_av := BufferCC.withTag(cdPcie(RegNext(ip.io.pcie_tfc.nph_av)))
  io.status.pcie_tfc_npd_av := BufferCC.withTag(cdPcie(RegNext(ip.io.pcie_tfc.npd_av)))
  io.status.cfg_bus_number := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.bus_number)))
  io.status.cfg_flr_in_process := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.flr_in_process)))
  io.status.cfg_hot_reset_out := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.hot_reset_out)))
  io.status.cfg_power_state_change_interrupt := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.power_state_change_interrupt)))
  io.status.cfg_interrupt_sent := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.sent)))
  io.status.cfg_interrupt_msi_sent := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msi.sent)))
  io.status.cfg_interrupt_msi_fail := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msi.fail)))
  io.status.cfg_interrupt_msix_enable := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msix.enable)))
  io.status.cfg_interrupt_msix_mask := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msix.mask)))
  io.status.cfg_interrupt_msix_vec_pending_status := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msix.vec_pending_status)))
  io.status.cfg_vf_status := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.vf_status(3 downto 0))))
  io.status.cfg_vf_power_state := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.vf_power_state(5 downto 0))))
  io.status.cfg_vf_tph_requester_enable := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.vf_tph_requester_enable(1 downto 0))))
  io.status.cfg_vf_tph_st_mode := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.vf_tph_st_mode(5 downto 0))))
  io.status.cfg_vf_flr_in_process := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg.vf_flr_in_process(1 downto 0))))
  io.status.cfg_interrupt_msix_vf_enable := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msix.vf_enable(1 downto 0))))
  io.status.cfg_interrupt_msix_vf_mask := BufferCC.withTag(cdPcie(RegNext(ip.io.cfg_interrupt.msix.vf_mask(1 downto 0))))
}
