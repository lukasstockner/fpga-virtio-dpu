package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axis.Axi4Stream
import spinal.lib.bus.amba4.axis.Axi4StreamConfig

case class PCIeCommands() extends Bundle {
  val eye_poll = Bits(4 bits)
  val cfg_space_pop = Bool()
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
}

case class CQ_TLP_User() extends Bundle {
  val first_be = Bits(4 bits)
  val last_be = Bits(4 bits)
  val byte_en = Bits(32 bits)
  val sop = Bool()
  val discontinue = Bool()
  val tph_present = Bool()
  val tph_type = UInt(2 bits)
  val tph_st_tag = UInt(8 bits)
  val parity = Bits(32 bits)
  val reserved = Bits(3 bits)
}

case class CQ_TLP() extends Bundle {
  val data = Bits(128 bits)
  val keep_dw = Bits(4 bits)
  val user = CQ_TLP_User()
}

case class CC_TLP_User() extends Bundle {
  val discontinue = Bool()
  val parity = Bits(32 bits)
}

case class CC_TLP() extends Bundle {
  val data = Bits(128 bits)
  val keep_dw = Bits(4 bits)
  val user = CC_TLP_User()
}

case class RQ_TLP_User() extends Bundle {
  val first_be = Bits(4 bits)
  val last_be = Bits(4 bits)
  val addr_offset = UInt(3 bits)
  val discontinue = Bool()
  val tph_present = Bool()
  val tph_type = UInt(2 bits)
  val tph_indirect_tag_en = Bool()
  val tph_st_tag = UInt(8 bits)
  val seq_num_lo = UInt(4 bits)
  val parity = Bits(32 bits)
  val seq_num_hi = UInt(2 bits)
}

case class RQ_TLP() extends Bundle {
  val data = Bits(128 bits)
  val keep_dw = Bits(4 bits)
  val user = RQ_TLP_User()
}

case class RC_TLP_User() extends Bundle {
  val byte_en = Bits(32 bits)
  val is_sof_0 = Bool()
  val is_sof_1 = Bool()
  val is_eof_0 = Bits(4 bits)
  val is_eof_1 = Bits(4 bits)
  val discontinue = Bool()
  val parity = Bits(32 bits)
}

case class RC_TLP() extends Bundle {
  val data = Bits(128 bits)
  val keep_dw = Bits(4 bits)
  val user = RC_TLP_User()
}

// The entire PCIe subsystem.
// Default clock domain is cdSys, and the component defines two additional
// clock domains (for the PCIe user logic and for DRP, respectively).
case class Pcie() extends Component {
  val io = new Bundle {
    val slot_rx = in port Vec.fill(4)(DiffPair())
    val slot_tx = out port Vec.fill(4)(DiffPair())
    val slot_clk = in port DiffPair()
    val slot_rst_n = in port Bool()

    val drp_clk = in port Bool() // 100Mhz!
    val drp = Vec.fill(5)(slave(bus.wishbone.Wishbone(10, 16)))

    val status = out port PCIeStatus()
    val commands = in port PCIeCommands()
    val done = out port PCIeDone()
  }

  val cdPcie = ClockDomain.internal("pcie")
  val cdDrp = ClockDomain.internal("pcie_drp")

  val ip = cdPcie(new PCIE4C(cdDrp))

  ip.io.pcie_cq.np_req := B(0)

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
  for (i <- 0 until 4) {
    ip.io.pci_exp_rxn(i) := io.slot_rx(i).n
    ip.io.pci_exp_rxp(i) := io.slot_rx(i).p
    io.slot_tx(i).n := ip.io.pci_exp_txn(i)
    io.slot_tx(i).p := ip.io.pci_exp_txp(i)
  }
  ip.io.sys_reset := io.slot_rst_n

  // Buffer incoming PCIe clock
  val pcieClockBuffer = IBUFDS_GTE4(0, 0)
  pcieClockBuffer.io.I := io.slot_clk.p
  pcieClockBuffer.io.IB := io.slot_clk.n
  pcieClockBuffer.io.CEB := False
  ip.io.sys_clk := pcieClockBuffer.io.ODIV2
  ip.io.sys_clk_gt := pcieClockBuffer.io.O

  // Connect clock domains
  cdPcie.clock := ip.io.user_clk
  cdPcie.reset := ip.io.user_reset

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
  ip.io.drp_addr := bridge.io.drpaddr.asBits
  ip.io.drp_di := bridge.io.drpdi
  ip.io.drp_en := bridge.io.drpen
  ip.io.drp_we := bridge.io.drpwe
  ip.io.drp_clk := cdDrp.readClockWire
  bridge.io.drpdo := ip.io.drp_do
  bridge.io.drprdy := ip.io.drp_rdy
  bridge.io.poll_addr := U(0)
  bridge.io.poll_active := False

  // Connect AXI-Stream
  val cqBus = Stream(Fragment(new CQ_TLP()))
  ip.io.m_axis_cq.tready := cqBus.ready
  cqBus.valid := ip.io.m_axis_cq.tvalid
  cqBus.payload.last := ip.io.m_axis_cq.tlast
  cqBus.payload.fragment.data := ip.io.m_axis_cq.tdata
  cqBus.payload.fragment.user.assignFromBits(ip.io.m_axis_cq.tuser)
  cqBus.payload.fragment.keep_dw := ip.io.m_axis_cq.tkeep

  val ccBus = Stream(Fragment(new CC_TLP()))
  ccBus.ready := ip.io.s_axis_cc.tready(0)
  ip.io.s_axis_cc.tvalid := ccBus.valid
  ip.io.s_axis_cc.tlast := ccBus.payload.last
  ip.io.s_axis_cc.tdata := ccBus.payload.fragment.data
  ip.io.s_axis_cc.tuser := ccBus.payload.fragment.user.asBits
  ip.io.s_axis_cc.tkeep := ccBus.payload.fragment.keep_dw

  val rqBus = Stream(Fragment(new RQ_TLP()))
  rqBus.ready := ip.io.s_axis_rq.tready(0)
  ip.io.s_axis_rq.tvalid := rqBus.valid
  ip.io.s_axis_rq.tlast := rqBus.payload.last
  ip.io.s_axis_rq.tdata := rqBus.payload.fragment.data
  ip.io.s_axis_rq.tuser := rqBus.payload.fragment.user.asBits
  ip.io.s_axis_rq.tkeep := rqBus.payload.fragment.keep_dw

  val rcBus = Stream(Fragment(new RC_TLP()))
  ip.io.m_axis_rc.tready := rcBus.ready
  rcBus.valid := ip.io.m_axis_rc.tvalid
  rcBus.payload.last := ip.io.m_axis_rc.tlast
  rcBus.payload.fragment.data := ip.io.m_axis_rc.tdata
  rcBus.payload.fragment.user.assignFromBits(ip.io.m_axis_rc.tuser)
  rcBus.payload.fragment.keep_dw := ip.io.m_axis_rc.tkeep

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

  // Dummy
  cqBus.ready := False
  rcBus.ready := False
  ccBus.payload.fragment.data := B(0)
  ccBus.payload.fragment.keep_dw := B(0)
  ccBus.payload.fragment.user.assignFromBits(B"33'x0")
  ccBus.payload.last := False
  ccBus.valid := False
  rqBus.payload.fragment.data := B(0)
  rqBus.payload.fragment.keep_dw := B(0)
  rqBus.payload.fragment.user.assignFromBits(B"62'x0")
  rqBus.payload.last := False
  rqBus.valid := False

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
