package spinalhdl.ip

import spinal.core._
import spinal.lib._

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
    val addr = in port UInt(10 bits)
    val function_number = in port UInt(8 bits)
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
    val register_number = out port UInt(10 bits)
    val function_number = out port UInt(8 bits)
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
    val vf_flr_func_num = in port UInt(8 bits)
    val vf_flr_done = in port Bool()
}

case class PcieAxiStream[T <: Data](userType: HardType[T]) extends Bundle with IMasterSlave {
  val tdata = Bits(128 bits)
  val tkeep = Bits(4 bits)
  val tuser = Bits(userType.getBitsWidth bits)
  val tlast = Bool()
  val tready = Bool()
  val tvalid = Bool()

  override def asMaster(): Unit = {
    out(tdata, tkeep, tuser, tlast, tvalid)
    in(tready)
  }

  def toTLP(): Stream[Fragment[TLP[T]]] = {
    val tlp = Stream(Fragment(TLP(userType())))
    tlp.valid <> this.tvalid
    tlp.ready <> this.tready
    tlp.payload.last <> this.tlast
    tlp.payload.fragment.data <> this.tdata
    tlp.payload.fragment.keep_dw <> this.tkeep
    if (this.tuser.isOutput) {
      tlp.payload.fragment.user.assignFromBits(this.tuser)
    } else {
      this.tuser := tlp.payload.fragment.user.asBits
    }
    tlp
  }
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

case class TLP[T <: Data](userType: HardType[T]) extends Bundle {
  val data = Bits(128 bits)
  val keep_dw = Bits(4 bits)
  val user = userType()
}

case class TLP_CQ_User() extends Bundle {
  // Byte-enable for first DW. Valid on first beat.
  val first_be = Bits(4 bits)
  // Byte-enable for last DW. Valid on first beat. Zero on one- or zero-DW payloads.
  val last_be = Bits(4 bits)
  // Byte-enable for current beat. Zero for descriptor. Derived from above.
  val byte_en = Bits(32 bits)
  // First beat of packet.
  val sop = Bool()
  // Discard packet. Only on tlast.
  val discontinue = Bool()
  // Packet contains TPH. Only on sop.
  val tph_present = Bool()
  // PH[1:0]. Only on tph_present.
  val tph_type = UInt(2 bits)
  // TPH steering tag. Only on tph_present.
  val tph_st_tag = UInt(8 bits)
  // Odd bytewise parity of tdata.
  val parity = Bits(32 bits)
  val reserved = Bits(3 bits)
}

case class TLP_CC_User() extends Bundle {
  // Discard packet. At any beat, applies to whole packet.
  val discontinue = Bool()
  // Odd bytewise parity of tdata. Zero if disabled.
  val parity = Bits(32 bits)
}

case class TLP_RQ_User() extends Bundle {
  // Byte-enable for first DW. Valid on first beat.
  val first_be = Bits(4 bits)
  // Byte-enable for last DW. Valid on first beat. Zero on one- or zero-DW payloads.
  val last_be = Bits(4 bits)
  // In address-aligned mode, byte lane mod 4 of payload start. Valid on first beat. Zero for DW-aligned.
  val addr_offset = UInt(3 bits)
  // Discard packet. Only on tlast.
  val discontinue = Bool()
  // Packet contains TPH. Only on sop.
  val tph_present = Bool()
  // PH[1:0]. Only on tph_present.
  val tph_type = UInt(2 bits)
  // Indicates that tph_st_tag indexes into table. Only on tph_present.
  val tph_indirect_tag_en = Bool()
  // TPH steering tag. Only on tph_present.
  val tph_st_tag = UInt(8 bits)
  // Sequence number for CC ordering. Only on sop. Low bits.
  val seq_num_lo = UInt(4 bits)
  // Odd bytewise parity of tdata.
  val parity = Bits(32 bits)
  // High bits of seq_num.
  val seq_num_hi = UInt(2 bits)
}

case class TLP_RC_User() extends Bundle {
  val byte_en = Bits(32 bits)
  val is_sof_0 = Bool()
  val is_sof_1 = Bool()
  val is_eof_0 = Bits(4 bits)
  val is_eof_1 = Bits(4 bits)
  val discontinue = Bool()
  val parity = Bits(32 bits)
}

case class PcieTLPAttributes() extends Bundle {
  val noSnoop = Bool()
  val relaxedOrdering = Bool()
  val idBasedOrdering = Bool()
}

case class PcieCQDescriptor() extends Bundle {
  val addressType = Bits(2 bits)
  val addressDW = UInt(62 bits)
  val dwordCount = UInt(11 bits)
  val reqType = Bits(4 bits)
  val reserved1 = Bool()
  val requester = Bits(16 bits)
  val tag = Bits(8 bits)
  val function = UInt(8 bits)
  val bar = UInt(3 bits)
  val barAperture = UInt(6 bits)
  val tc = Bits(3 bits)
  val attrs = PcieTLPAttributes()
  val reserved2 = Bool()
}

case class PcieCCDescriptor() extends Bundle {
  val lowerAddr = UInt(7 bits)
  val reserved1 = Bool()
  val addressType = Bits(2 bits)
  val reserved2 = Bits(6 bits)
  val byteCount = UInt(13 bits)
  val lockedRead = Bool()
  val reserved3 = Bits(2 bits)
  val dwordCount = UInt(11 bits)
  val status = Bits(3 bits)
  val poisoned = Bool()
  val reserved4 = Bool()
  val requester = Bits(16 bits)
  val tag = Bits(8 bits)
  val completerFunc = UInt(8 bits)
  val completerBus = UInt(8 bits)
  val completerIdEnable = Bool()
  val tc = Bits(3 bits)
  val attrs = PcieTLPAttributes()
  val forceECRC = Bool()
}

case class PcieRQDescriptor() extends Bundle {
  val addressType = Bits(2 bits)
  val addressDW = UInt(62 bits)
  val dwordCount = UInt(11 bits)
  val reqType = Bits(4 bits)
  val poisoned = Bool()
  val requesterFunc = UInt(8 bits)
  val requesterBus = UInt(8 bits)
  val tag = UInt(8 bits)
  val completerFunc = UInt(8 bits)
  val completerBus = UInt(8 bits)
  val requesterIdEnable = Bool()
  val tc = Bits(3 bits)
  val attrs = PcieTLPAttributes()
  val forceECRC = Bool()
}

case class PcieRCDescriptor() extends Bundle {
  val lowerAddr = UInt(12 bits)
  val errorCode = Bits(4 bits)
  val byteCount = UInt(13 bits)
  val lockedRead = Bool()
  val requestCompleted = Bool()
  val reserved1 = Bool()
  val dwordCount = UInt(11 bits)
  val status = Bits(3 bits)
  val poisoned = Bool()
  val reserved2 = Bool()
  val requester = Bits(16 bits)
  val tag = UInt(8 bits)
  val completerFunc = UInt(8 bits)
  val completerBus = UInt(8 bits)
  val reserved3 = Bool()
  val tc = Bits(3 bits)
  val attrs = PcieTLPAttributes()
  val reserved4 = Bool()
}

case class Drp() extends Bundle {
  val clk =in port Bool()
  val rdy = out port Bool()
  val en = in port Bool()
  val we = in port Bool()
  val addr = in port Bits(10 bits)
  val _do = out port Bits(16 bits)
  val di = in port Bits(16 bits)

  _do.setPartialName("do")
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

    val free_run_clock = (drpClockDomain != null) generate (in port Bool())

    // Incoming requests from the link.
    val m_axis_cq = master(PcieAxiStream(TLP_CQ_User()))

    // IP-internal credit counter for incoming non-posted requests.
    val pcie_cq = PcieCQControl()

    // Responses to incoming requests from the link.
    // Maintain data while tvalid is high.
    val s_axis_cc = slave(PcieAxiStream(TLP_CC_User()))

    // Outgoing requests to the link.
    // Maintain data while tvalid is high.
    val s_axis_rq = slave(PcieAxiStream(TLP_RQ_User()))

    // Ordering and optional tag info for outgoing requests.
    val pcie_rq = PcieRQControl()

    // Responses to outgoing requests to the link.
    val m_axis_rc = master(PcieAxiStream(TLP_RC_User()))

    val pcie_tfc = PcieTXFlowControl()

    val cfg = PcieCfg()
    val cfg_fc = PcieCfgCredits()
    val cfg_msg = PcieCfgMessages()
    val cfg_mgmt = slave(PcieCfgMgmt())
    val cfg_ext = PcieCfgExt()

    val cfg_interrupt = PcieInterrupt()

    val ext_ch_gt = (drpClockDomain != null) generate PcieGtDrp(4)

    val drp = (drpClockDomain != null) generate Drp()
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

  if (drpClockDomain != null) {
    ClockDomainTag(drpClockDomain)(
      io.ext_ch_gt,
      io.drp,
    )
  }

  noIoPrefix()
  setBlackBoxName("pcie")
}
