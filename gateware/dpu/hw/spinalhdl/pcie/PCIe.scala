package spinalhdl.pcie

import spinalhdl._
import spinalhdl.ip._
import spinalhdl.WishboneUtils._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axilite._
import spinal.lib.bus.amba4.axis._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping
import spinal.lib.bus.misc.OrMapping
import spinal.lib.bus.misc.InvertMapping

case class PCIeControl() extends Bundle {
  val oprom_enable = Bool()
  val sniffer_enable = Bool()
  val sniffer_ring_start = UInt(32 bits)
  val sniffer_ring_end = UInt(32 bits)
  val sniffer_ring_read = UInt(32 bits)
}

case class PCIeCommands() extends Bundle {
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

  val sniffer_ring_write = UInt(32 bits)
  val sniffer_timer = UInt(48 bits)
}

// The entire PCIe subsystem.
// Default clock domain is cdSys, and the component defines an additional
// clock domain for the PCIe user logic.
case class PcieSystem(with_sniffer: Boolean, with_phy: Boolean, s: Settings) extends Component {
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

    val vio_queue_ready = out port Bits(s.numQueues bits)
    val vio_complete_cmd = slave Stream (MessageCompleteCmd(s))

    // Channel to read message data
    val vio_read_req = slave Stream (MessageReadReq(s))
    val vio_read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val vio_write_cmd = slave Stream(Fragment(MessageWriteCmd(s)))

    // Channel to resolve queue numbers to message info
    val vio_message_req = slave Stream (UInt(s.queueBits))
    val vio_message_rsp = master Stream (MessageInfo(s))

    val soc_bus = slave(new Wishbone(WishboneConfig(16, 32, 4)))
  }

  val cdPcie = ClockDomain.internal("pcie")
  val cdDrpCore = ClockDomain.internal("pcie_drp_core")
  val cdDrpGty = ClockDomain.internal("pcie_drp_gty")

  val ip = cdPcie(new PCIE4C(cdDrpCore, cdDrpGty))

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
  ResetCtrl.asyncAssertSyncDeassertDrive(ip.io.user_reset, cdPcie)
  cdDrpCore.clock := io.free_clk
  ResetCtrl.asyncAssertSyncDeassertDrive(ip.io.user_reset, cdDrpCore)
  cdDrpGty.clock := ip.io.ext_ch_gt_drpclk
  ResetCtrl.asyncAssertSyncDeassertDrive(ip.io.user_reset, cdDrpGty)

  // Connect AXI-Stream
  val cqBus = Stream(Fragment(TLP(TLP_CQ_User())))
  val ccBus = Stream(Fragment(TLP(TLP_CC_User())))
  val rqBus = Stream(Fragment(TLP(TLP_RQ_User())))
  val rcBus = Stream(Fragment(TLP(TLP_RC_User())))

  if (with_sniffer) {
    val sniffer = PcieSniffer(cdPcie)

    cdPcie {
      val (cq0, cq1) = StreamFork2(ip.io.m_axis_cq.toTLP())
      val (cc0, cc1) = StreamFork2(ccBus)
      val (rq0, rq1) = StreamFork2(rqBus)
      val (rc0, rc1) = StreamFork2(ip.io.m_axis_rc.toTLP())

      sniffer.io.cq <-/< cq1
      sniffer.io.cc <-/< cc1
      sniffer.io.rq <-/< rq1
      sniffer.io.rc <-/< rc1

      cqBus <-/< cq0
      ip.io.s_axis_cc.toTLP() <-/< cc0
      ip.io.s_axis_rq.toTLP() <-/< rq0
      rcBus <-/< rc0
    }

    sniffer.io.dmaBus >> io.dmaBus
    io.status.sniffer_ring_write := sniffer.io.ringWrite
    sniffer.io.ringStart := io.control.sniffer_ring_start
    sniffer.io.ringEnd := io.control.sniffer_ring_end
    sniffer.io.ringRead := io.control.sniffer_ring_read
    sniffer.io.enabled := io.control.sniffer_enable
    io.status.sniffer_timer := sniffer.io.timer
  } else {
    io.status.sniffer_ring_write := U(0)
    cqBus <-/< ip.io.m_axis_cq.toTLP()
    ccBus >/-> ip.io.s_axis_cc.toTLP()
    rqBus >/-> ip.io.s_axis_rq.toTLP()
    rcBus <-/< ip.io.m_axis_rc.toTLP()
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

  val wishbone_cc = WishboneCC(io.soc_bus.config, ClockDomain.current, cdPcie)
  val wb_virtio = new Wishbone(io.soc_bus.config)
  // Config bus should always be available, regardless of PCIe clock
  val wb_config_bus = new Wishbone(io.soc_bus.config)
  val wb_config_mapping = MaskMapping(0x4400, 0xff00)
  WishboneDecoder(
    io.soc_bus,
    List(
      (wb_config_bus, wb_config_mapping),
      (wishbone_cc.io.m, InvertMapping(wb_config_mapping)),
    )
  )
  val config_bus = new WishboneSlaveFactory(wb_config_bus.adapt(WishboneConfig(8, 32, 4), true, false))
  config_bus.read(address = 0,  bitOffset = 0,  that = U(s.numFunctions, 8 bits), documentation = "numFunctions")
  config_bus.read(address = 0,  bitOffset = 16, that = U(s.numQueues, 16 bits), documentation = "numQueues")
  config_bus.read(address = 4,  bitOffset = 0,  that = U(s.readBufferLength, 32 bits), documentation = "readBufferLength")
  config_bus.read(address = 8,  bitOffset = 0,  that = U(s.messageSlotCount, 16 bits), documentation = "messageSlotCount")
  config_bus.read(address = 8,  bitOffset = 16, that = U(s.descriptorsPerMessage, 16 bits), documentation = "descriptorsPerMessage")
  config_bus.read(address = 12, bitOffset = 0,  that = U(s.queueSize, 16 bits), documentation = "queueSize")
  config_bus.read(address = 12, bitOffset = 16, that = U(s.msiXVectors, 16 bits), documentation = "msiXVectors")
  val pcie_vid = config_bus.createReadAndWrite(address = 16, bitOffset = 0, dataType = Bits(16 bits), documentation = "pcieVendorId") init 0x1AF4
  val pcie_subvid = config_bus.createReadAndWrite(address = 16, bitOffset = 16, dataType = Bits(16 bits), documentation = "pcieSubVendorId") init 0x0000
  val pcie_did = Vec.tabulate(4)(pf => config_bus.createReadAndWrite(address = 20 + 4*pf, bitOffset = 0, dataType = Bits(16 bits), documentation = s"pcieDeviceId$pf") init 0x1041)
  val pcie_subdid = Vec.tabulate(4)(pf => config_bus.createReadAndWrite(address = 20 + 4*pf, bitOffset = 16, dataType = Bits(16 bits), documentation = s"pcieSubDeviceId$pf") init 0x0000)
  val pcie_rev = Vec.tabulate(4)(pf => config_bus.createReadAndWrite(address = 36, bitOffset = 8*pf, dataType = Bits(8 bits), documentation = s"pcieDeviceRev$pf") init 0x01)
  config_bus.printDataModel()

  // The other bus connections live in the PCIe clock domain
  val wishbone = new ClockingArea(cdPcie) {
    // Technically BufferCC might cause intermediate glitches for changing multi-bit signals, but here that's fine.
    ip.io.cfg.vend_id := BufferCC.withTag(pcie_vid)
    ip.io.cfg.subsys_vend_id := BufferCC.withTag(pcie_subvid)
    ip.io.cfg.dev_id_pf.lazyZip(pcie_did).foreach(_ := BufferCC.withTag(_))
    ip.io.cfg.subsys_id_pf.lazyZip(pcie_subdid).foreach(_ := BufferCC.withTag(_))
    ip.io.cfg.rev_id_pf.lazyZip(pcie_rev).foreach(_ := BufferCC.withTag(_))

    val wb_drp_gty = Vec.fill(4)(new Wishbone(wishbone_cc.c))
    for (i <- 0 until 4) {
      val bridge = cdDrpGty(DrpBridge())
      bridge.io.wishbone << wb_drp_gty(i).adapt(bridge.config, true, true).cc(cdPcie, cdDrpGty)
      ip.io.ext_ch_gt_drp.connect(i, bridge.io.drp)
    }

    val wb_drp_core = new Wishbone(wishbone_cc.c)
    val bridge = cdDrpCore(DrpBridge())
    bridge.io.wishbone << wb_drp_core.adapt(bridge.config, true, true).cc(cdPcie, cdDrpCore)
    ip.io.drp <> bridge.io.drp

    WishboneDecoder(
      wishbone_cc.io.s,
      List(
        (wb_drp_core, MaskMapping(0x4000, 0xfc00)),
        (wb_virtio, OrMapping(List(MaskMapping(0x5000, 0xf000), MaskMapping(0x6000, 0xe000)))),
        (wb_drp_gty(0), MaskMapping(0x1000, 0xfc00)),
        (wb_drp_gty(1), MaskMapping(0x1400, 0xfc00)),
        (wb_drp_gty(2), MaskMapping(0x1800, 0xfc00)),
        (wb_drp_gty(3), MaskMapping(0x1c00, 0xfc00)),
      )
    )
  }

  // Virtio
  val oprom_enable = RegNext(io.control.oprom_enable)
  cdPcie({
    val bar = PcieBasicBars(s)
    bar.io.req << cqBus
    bar.io.rsp >> ccBus
    bar.io.oprom_enable := BufferCC.withTag(oprom_enable)

    val queues = VirtioQueues(s)
    queues.io.tlp_rq >-> rqBus
    queues.io.tlp_rc <-< rcBus

    val config = VirtioConfig(s)
    config.io.queue_info_req << queues.io.queue_info_req
    config.io.queue_info_rsp >> queues.io.queue_info_rsp
    config.io.queue_kick >> queues.io.queue_kick
    config.io.queue_reset >> queues.io.queue_reset
    config.io.soc_bus << wb_virtio

    val reset_vf = Counter(252)
    ip.io.cfg.vf_flr_func_num := reset_vf.value + 4
    ip.io.cfg.vf_flr_done := False
    ip.io.cfg.flr_done := B(0)
    config.io.func_reset.setIdle()
    when (ip.io.cfg.vf_flr_in_process(reset_vf.value)) {
      config.io.func_reset.valid := True
      config.io.func_reset.payload := (reset_vf.value + 4).resized
      when (config.io.func_reset.fire) {
        ip.io.cfg.vf_flr_done := True
        reset_vf.increment()
      }
    } otherwise {
      reset_vf.increment()
      when (ip.io.cfg.flr_in_process.orR) {
        val func = OHToUInt(OHMasking.first(ip.io.cfg.flr_in_process))
        config.io.func_reset.valid := True
        config.io.func_reset.payload := func.resized
        when (config.io.func_reset.fire) {
          ip.io.cfg.flr_done(func) := True
        }
      }
    }

    val msix = VirtioMsiX(s)
    msix.io.req >> queues.io.msix_tlp_rq
    msix.io.trigger << queues.io.msix_trigger

    WishboneDecoder(bar.io.bus, List(
      (config.io.bus, MaskMapping(0x00000, 0x00c00)),
      (msix.io.bus, MaskMapping(0x00400, 0x00e00)),
    ))

    queues.io.read_req << io.vio_read_req
    queues.io.read_rsp >> io.vio_read_rsp
    queues.io.write_cmd << io.vio_write_cmd
    queues.io.message_req << io.vio_message_req
    queues.io.message_rsp >> io.vio_message_rsp
    io.vio_queue_ready := queues.io.queue_ready
    queues.io.complete_cmd << io.vio_complete_cmd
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
