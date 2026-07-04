package loopback

import spinal.core._
import spinal.lib._

// GTY Transceiver, generated via Wizard
case class GTY(module: String, rxClk: ClockDomain, txClk: ClockDomain)
    extends BlackBox {
  val io = new Bundle {
    val gtwiz_userclk_tx_active_in = in port Bool()
    val gtwiz_userclk_rx_active_in = in port Bool()

    val gtwiz_reset_clk_freerun_in = in port Bool()
    val gtwiz_reset_all_in = in port Bool()
    val gtwiz_reset_tx_pll_and_datapath_in = in port Bool()
    val gtwiz_reset_tx_datapath_in = in port Bool()
    val gtwiz_reset_rx_pll_and_datapath_in = in port Bool()
    val gtwiz_reset_rx_datapath_in = in port Bool()
    val gtwiz_reset_qpll0lock_in = in port Bool()
    val gtwiz_reset_rx_cdr_stable_out = out port Bool()
    val gtwiz_reset_tx_done_out = out port Bool()
    val gtwiz_reset_rx_done_out = out port Bool()
    val gtwiz_reset_qpll0reset_out = out port Bool()

    val drpclk_in = in port Bool()
    val drpen_in = in port Bool()
    val drpwe_in = in port Bool()
    val drpaddr_in = in port UInt(10 bits)
    val drpdi_in = in port Bits(16 bits)
    val drpdo_out = out port Bits(16 bits)
    val drprdy_out = out port Bool()

    val eyescantrigger_in = in port Bool()
    val eyescandataerror_out = out port Bool()

    val loopback_in = in port Bits(3 bits)

    val gtpowergood_out = out port Bool()

    val gtytxn_out = out port Bool()
    val gtytxp_out = out port Bool()
    val gtyrxn_in = in port Bool()
    val gtyrxp_in = in port Bool()

    val qpll0clk_in = in port Bool()
    val qpll0refclk_in = in port Bool()
    val qpll1clk_in = in port Bool()
    val qpll1refclk_in = in port Bool()

    val rxdata_out = out port Bits(128 bits)
    val rxdatavalid_out = out port Bits(2 bits)
    val rxheader_out = out port Bits(6 bits)
    val rxheadervalid_out = out port Bits(2 bits)
    val rxstartofseq_out = out port Bits(2 bits)
    val rxgearboxslip_in = in port Bool()
    val rxusrclk_in = in port Bool()
    val rxusrclk2_in = in port Bool()
    val rxoutclk_out = out port Bool()
    val rxpmaresetdone_out = out port Bool()
    val rxprgdivresetdone_out = out port Bool()

    val eyescanreset_in = in port Bool()
    val gtrxresetsel_in = in port Bool()
    val rxresetdone_out = out port Bool()

    val txdata_in = in port Bits(128 bits)
    val txheader_in = in port Bits(6 bits)
    val txsequence_in = in port Bits(7 bits)
    val txusrclk_in = in port Bool()
    val txusrclk2_in = in port Bool()
    val txoutclk_out = out port Bool()
    val txpmaresetdone_out = out port Bool()
    val txprgdivresetdone_out = out port Bool()
  }

  // Signals that are synchronous to RXUSRCLK2
  ClockDomainTag(rxClk)(
    io.rxdata_out,
    io.rxdatavalid_out,
    io.rxheader_out,
    io.rxheadervalid_out,
    io.rxstartofseq_out,
    io.rxgearboxslip_in,
    io.gtwiz_reset_rx_done_out,
    io.rxresetdone_out,
  )

  // Signals that are synchronous to TXUSRCLK2
  ClockDomainTag(txClk)(
    io.txdata_in,
    io.txheader_in,
    io.txsequence_in,
    io.gtwiz_reset_tx_done_out
  )

  // Signals that are synchronous to the freerunning clock
  // (which is the main clock domain)
  ClockDomainTag(this.clockDomain)(
    io.gtwiz_reset_rx_cdr_stable_out,
    io.gtwiz_reset_qpll0reset_out
  )

  // Other signals are async

  mapCurrentClockDomain(io.gtwiz_reset_clk_freerun_in, io.gtwiz_reset_all_in)
  noIoPrefix()
  setBlackBoxName(module)
}

// Signals emitted by the GTY IP block to drive the user clock source
case class GTYClockSource() extends Bundle {
  val pma_done = Bool()
  val prgdiv_done = Bool()
  val outclk = Bool()
}

// Signals produced by a GTY Common QPLL
case class QPLLOutput() extends Bundle {
  val outclk = Bool()
  val outrefclk = Bool()
  val lock = Bool()
}

// Represents a GTY_COMMON block.
// Technically not an IP, but copy-pasted Verilog from the generated example.
case class GTYCommon() extends BlackBox {
  val io = new Bundle {
    val qpll0_refclk = in port Bool()
    val qpll0_reset = in port Bool()
    val qpll0 = out port QPLLOutput()
  }
  noIoPrefix()
  setBlackBoxName("gty_common")
}

case class VIO() extends BlackBox {
  val io = new Bundle {
    val clk = in port Bool()
    val probe_in0 = in port Bits(4 bits)
    val probe_in1 = in port Bits(4 bits)
    val probe_in2 = in port Bits(4 bits)
    val probe_in3 = in port Bits(4 bits)
    val probe_in4 = in port UInt(48 bits)
    val probe_in5 = in port UInt(48 bits)
    val probe_in6 = in port UInt(48 bits)
    val probe_in7 = in port UInt(48 bits)
    val probe_in8 = in port UInt(48 bits)
    val probe_in9 = in port UInt(48 bits)
    val probe_in10 = in port UInt(48 bits)
    val probe_in11 = in port UInt(48 bits)
    val probe_in12 = in port Bits(36 bits)
    val probe_in13 = in port Bits(36 bits)
    val probe_in14 = in port Bits(36 bits)
    val probe_in15 = in port Bits(36 bits)
    val probe_out0 = out port Bool()
    val probe_out1 = out port Bits(4 bits)
    val probe_out2 = out port Bits(4 bits)
    val probe_out3 = out port Bits(4 bits)
    val probe_out4 = out port Bits(4 bits)
  }
  mapCurrentClockDomain(io.clk)
  noIoPrefix()
  setBlackBoxName("vio")
}

case class PcieInterruptMsiX() extends Bundle {
    val enable = out port Bits(4 bits)
    val mask = out port Bits(4 bits)
    val vf_enable = out port Bits(252 bits)
    val vf_mask = out port Bits(252 bits)
    val data = in port Bits(32 bits)
    val address = in port Bits(64 bits)
    val int = in port Bool()
    val vec_pending = in port Bits(2 bits)
    val vec_pending_status = out port Bool()
}

case class PcieInterruptMsi() extends Bundle {
    val sent = out port Bool()
    val fail = out port Bool()
    val function_number = in port Bits(8 bits)
}

case class PcieInterrupt() extends Bundle {
    val int = in port Bits(4 bits)
    val pending = in port Bits(4 bits)
    val sent = out port Bool()

    val msi = PcieInterruptMsi()

    val msix = PcieInterruptMsiX()
}

case class PcieCfgMgmt() extends Bundle with IMasterSlave {
    val addr = in port Bits(10 bits)
    val function_number = in port Bits(8 bits)
    val write = in port Bool()
    val write_data = in port Bits(32 bits)
    val byte_enable = in port Bits(4 bits)
    val read = in port Bool()
    val read_data = out port Bits(32 bits)
    val read_write_done = out port Bool()
    val debug_access = in port Bool()

    override def asMaster(): Unit = {
      out(addr, function_number, write, write_data, byte_enable, read, debug_access)
      in(read_data, read_write_done)
    }
}

case class PcieCfgExt() extends Bundle {
    val read_received = out port Bool()
    val write_received = out port Bool()
    val register_number = out port Bits(10 bits)
    val function_number = out port Bits(8 bits)
    val write_data = out port Bits(32 bits)
    val write_byte_enable = out port Bits(4 bits)
    val read_data = in port Bits(32 bits)
    val read_data_valid = in port Bool()
}

case class PcieCfgCredits() extends Bundle {
    val ph = out port Bits(8 bits)
    val pd = out port Bits(12 bits)
    val nph = out port Bits(8 bits)
    val npd = out port Bits(12 bits)
    val cplh = out port Bits(8 bits)
    val cpld = out port Bits(12 bits)
    val sel = in port Bits(3 bits)
}

case class PcieCfgMessages() extends Bundle {
    val received = out port Bool()
    val received_data = out port Bits(8 bits)
    val received_type = out port Bits(5 bits)
}

case class PcieCfg() extends Bundle {
    val phy_link_down = out port Bool()
    val phy_link_status = out port Bits(2 bits)
    val negotiated_width = out port Bits(3 bits)
    val current_speed = out port Bits(2 bits)
    val max_payload = out port Bits(2 bits)
    val max_read_req = out port Bits(3 bits)
    val function_status = out port Bits(16 bits)
    val function_power_state = out port Bits(12 bits)
    val vf_status = out port Bits(504 bits)
    val vf_power_state = out port Bits(756 bits)
    val link_power_state = out port Bits(2 bits)

    val err_cor_out = out port Bool()
    val err_nonfatal_out = out port Bool()
    val err_fatal_out = out port Bool()
    val local_error_valid = out port Bool()
    val local_error_out = out port Bits(5 bits)
    val ltssm_state = out port Bits(6 bits)
    val rx_pm_state = out port Bits(2 bits)
    val tx_pm_state = out port Bits(2 bits)
    val rcb_status = out port Bits(4 bits)
    val obff_enable = out port Bits(2 bits)
    val pl_status_change = out port Bool()
    val tph_requester_enable = out port Bits(4 bits)
    val tph_st_mode = out port Bits(12 bits)
    val vf_tph_requester_enable = out port Bits(252 bits)
    val vf_tph_st_mode = out port Bits(756 bits)

    val dsn = in port Bits(64 bits)
    val bus_number = out port Bits(8 bits)
    val config_space_enable = in port Bool()
    val ds_port_number = in port Bits(8 bits)
    val ds_bus_number = in port Bits(8 bits)
    val ds_device_number = in port Bits(5 bits)
    val err_cor_in = in port Bool()
    val err_uncor_in = in port Bool()
    val flr_in_process = out port Bits(4 bits)
    val flr_done = in port Bits(4 bits)
    val hot_reset_in = in port Bool()
    val hot_reset_out = out port Bool()
    val link_training_enable = in port Bool()
    val power_state_change_ack = in port Bool()
    val power_state_change_interrupt = out port Bool()
    val req_pm_transition_l23_ready = in port Bool()
    val vf_flr_in_process = out port Bits(252 bits)
    val vf_flr_func_num = in port Bits(8 bits)
    val vf_flr_done = in port Bool()
}

case class PcieCQ() extends Bundle {
    val tdata = out port Bits(128 bits) // Data
    val tkeep = out port Bits(4 bits) // DW valid
    /* Table 10
     * 3:0 - first_be - Byte-enable for first DW. Valid on first beat.
     * 7:4 - last_be - Byte-enable for last DW. Valid on first beat. Zero on one- or zero-DW payloads.
     * 39:8 - byte_en - Byte-enable for current beat. Zero for descriptor. Derived from above.
     * 40 - sop - First beat of packet
     * 41 - discontinue - Discard packet. Only on tlast.
     * 42 - tph_present - Packet contains TPH. Only on sop.
     * 44:43 - tph_type - PH[1:0]. Only on tph_present.
     * 52:45 - tph_st_tag - TPH steering tag. Only on tph_present.
     * 84:53 - parity - Odd bytewise parity of tdata.
     * 87:85 - reserved.
     */
    val tuser = out port Bits(88 bits)
    val tlast = out port Bool() // Last beat of packet
    val tready = in port Bool()
    val tvalid = out port Bool()
}

case class PcieCC() extends Bundle {
    val tdata = in port Bits(128 bits) // Data
    val tkeep = in port Bits(4 bits) // DW valid
    /* Table 12
     * 0 - discontinue - Discard packet. At any beat, applies to whole packet.
     * 31:1 - parity - Odd bytewise parity of tdata. Zero if disabled.
     */
    val tuser = in port Bits(33 bits)
    val tlast = in port Bool() // Last beat of packet
    val tready = out port Bits(4 bits) // All bits are identical
    val tvalid = in port Bool()
}

case class PcieRQ() extends Bundle {
    val tdata = in port Bits(128 bits) // Data
    val tkeep = in port Bits(4 bits) // DW valid
    val tuser = in port Bits(62 bits)
    /* Table 14
     * 3:0 - first_be - Byte-enable for first DW. Valid on first beat.
     * 7:4 - last_be - Byte-enable for last DW. Valid on first beat. Zero on one- or zero-DW payloads.
     * 10:8 - addr_offset - In address-aligned mode, byte lane mod 4 of payload start. Valid on first beat. Zero for DW-aligned.
     * 11 - discontinue - Discard packet. Only on tlast.
     * 12 - tph_present - Packet contains TPH. Only on sop.
     * 14:13 - tph_type - PH[1:0]. Only on tph_present.
     * 15 - tph_indirect_tag_en - Indicates that tph_st_tag indexes into table. Only on tph_present.
     * 23:16 - tph_st_tag - TPH steering tag. Only on tph_present.
     * 27:24 - seq_num - Sequence number for CC ordering. Only on sop.
     * 59:28 - parity - Odd bytewise parity of tdata.
     * 61:60 - seq_num - high bits.
     */
    val tlast = in port Bool() // Last beat of packet
    val tready = out port Bits(4 bits) // All bits are identical
    val tvalid = in port Bool()
}

case class PcieRC() extends Bundle {
    val tdata = out port Bits(128 bits)
    val tkeep = out port Bits(4 bits)
    val tlast = out port Bool()
    val tready = in port Bool()
    val tuser = out port Bits(75 bits)
    val tvalid = out port Bool()
}

case class PcieCQControl() extends Bundle {
    val np_req = in port Bits(2 bits) // Selectively increment np_req_count
    val np_req_count = out port Bits(6 bits) // Number of credits the IP block has for delivering non-posted requests (may lag changes by a few clocks)
}

case class PcieRQControl() extends Bundle {
    val seq_num0 = out port Bits(6 bits) // Outputs seq_num if packet can no longer be passed by packet on CC
    val seq_num_vld0 = out port Bool() // seq_num0 is valid
    val seq_num1 = out port Bits(6 bits) // Unused, 512b only
    val seq_num_vld1 = out port Bool() // Unused, 512b only
    val tag0 = out port Bits(8 bits) // Unused, CLIENT_TAG=0 only
    val tag1 = out port Bits(8 bits) // Unused, 512b only
    val tag_av = out port Bits(4 bits) // Unused, CLIENT_TAG=0 only
    val tag_vld0 = out port Bool() // Unused, CLIENT_TAG=0 only
    val tag_vld1 = out port Bool() // Unused, 512b only
}

case class PcieTXFlowControl() extends Bundle {
    val nph_av = out port Bits(4 bits)
    val npd_av = out port Bits(4 bits)
}

case class PcieGtDrp(lanes: Int) extends Bundle {
    val drpclk = out port Bool()
    val drprdy = out port Bits(lanes bits)
    val drpen = in port Bits(lanes bits)
    val drpwe = in port Bits(lanes bits)
    val drpaddr = in port Bits(10*lanes bits)
    val drpdo = out port Bits(16*lanes bits)
    val drpdi = in port Bits(16*lanes bits)
}

case class PCIE4C(drpClockDomain: ClockDomain) extends BlackBox {
  val io = new Bundle {
    val pci_exp_txn = out port Bits(4 bits)
    val pci_exp_txp = out port Bits(4 bits)
    val pci_exp_rxn = in port Bits(4 bits)
    val pci_exp_rxp = in port Bits(4 bits)

    val sys_clk = in port Bool()
    val sys_clk_gt = in port Bool()
    val sys_reset = in port Bool()

    val user_clk = out port Bool()
    val user_reset = out port Bool()
    val user_lnk_up = out port Bool()

    val phy_rdy_out = out port Bool()

    val free_run_clock = in port Bool()

    // Incoming requests from the link.
    val m_axis_cq = PcieCQ()

    // IP-internal credit counter for incoming non-posted requests.
    val pcie_cq = PcieCQControl()

    // Responses to incoming requests from the link.
    // Maintain data while tvalid is high.
    val s_axis_cc = PcieCC()

    // Outgoing requests to the link.
    // Maintain data while tvalid is high.
    val s_axis_rq = PcieRQ()

    // Ordering and optional tag info for outgoing requests.
    val pcie_rq = PcieRQControl()

    // Responses to outgoing requests to the link.
    val m_axis_rc = PcieRC()

    val pcie_tfc = PcieTXFlowControl()

    val cfg = PcieCfg()
    val cfg_fc = PcieCfgCredits()
    val cfg_msg = PcieCfgMessages()
    val cfg_mgmt = slave(PcieCfgMgmt())
    val cfg_ext = PcieCfgExt()

    val cfg_interrupt = PcieInterrupt()

    val ext_ch_gt = PcieGtDrp(4)

    val drp_clk = in port Bool()
    val drp_rdy = out port Bool()
    val drp_en = in port Bool()
    val drp_we = in port Bool()
    val drp_addr = in port Bits(10 bits)
    val drp_do = out port Bits(16 bits)
    val drp_di = in port Bits(16 bits)
  }

  ClockDomainTag(this.clockDomain)(
    io.user_lnk_up,
    io.phy_rdy_out,
    io.m_axis_cq,
    io.s_axis_cc,
    io.s_axis_rq,
    io.m_axis_rc,
    io.pcie_cq,
    io.pcie_rq,
    io.pcie_tfc,
    io.cfg,
    io.cfg_fc,
    io.cfg_msg,
    io.cfg_mgmt,
    io.cfg_ext,
    io.cfg_interrupt,
    //io.cfg_pm_aspm,
  )

  ClockDomainTag(drpClockDomain)(
    io.ext_ch_gt,
    io.drp_rdy,
    io.drp_en,
    io.drp_we,
    io.drp_addr,
    io.drp_do,
    io.drp_di,
  )

  noIoPrefix()
  setBlackBoxName("pcie")
}
