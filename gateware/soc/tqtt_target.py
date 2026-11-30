#!/usr/bin/env python3

from migen import *
from migen.genlib.cdc import AsyncResetSynchronizer, MultiReg

from litex.gen import *
from litex.build import tools

from soc import tqtt_platform

from litex.soc.cores.clock import *
from litex.soc.integration.soc import *
from litex.soc.integration.builder import *
from litex.soc.cores.led import LedChaser
from litex.soc.cores.gpio import GPIOIn
from litex.soc.cores.bitbang import I2CMaster

from liteeth.phy import LiteEthPHYGMIIMII

from litespi.spi_nor_flash_module import SpiNorFlashModule
from litespi.opcodes import SpiNorFlashOpCodes
from litespi.ids import SpiNorFlashManufacturerIDs
from litespi.phy.generic import LiteSPIXilinxUSPHY

from litex.soc.interconnect import csr, wishbone, axi

from pathlib import Path
import math

class QSFP(LiteXModule):
    def __init__(self, path, platform, pads_serdes, pads_clock, pads_pcie) -> None:
        super().__init__()

        counters = {
            "block_lock_for_0": 48,
            "block_lock_for_1": 48,
            "block_lock_for_2": 48,
            "block_lock_for_3": 48,
            "marker_lock_for_0": 48,
            "marker_lock_for_1": 48,
            "marker_lock_for_2": 48,
            "marker_lock_for_3": 48,
            "aligned_for": 48,
            "idle_blocks": 64,
            "ordered_blocks": 64,
            "packet_blocks": 64,
            "invalid_blocks": 64,
        }

        status = {
            ("nic", "pcs"): {
                "block_lock": 4,
                "marker_lock": 4,
                "aligned": 1,
                "overflow": 1,
            },
            ("nic", "pma"): {
                "qpll_lock": 1,
                "rx_clock": 4,
                "tx_clock": 1,
                "rx_running": 4,
                "tx_running": 4,
            },
            ("nic_autoneg_0", "autoneg_0"): {
                "block_lock": 1,
                "page_lock": 1,
                "page": 48,
            },
            ("nic_autoneg_1", "autoneg_1"): {
                "block_lock": 1,
                "page_lock": 1,
                "page": 48,
            },
            ("nic_autoneg_2", "autoneg_2"): {
                "block_lock": 1,
                "page_lock": 1,
                "page": 48,
            },
            ("nic_autoneg_3", "autoneg_3"): {
                "block_lock": 1,
                "page_lock": 1,
                "page": 48,
            },
            ("pcie_controller", "link"): {
                "user_lnk_up": 1,
                "phy_rdy_out": 1,
                "cfg_phy_link_down": 1,
                "cfg_phy_link_status": 2,
                "cfg_negotiated_width": 3,
                "cfg_current_speed": 2,
                "cfg_link_power_state": 2,
                "cfg_ltssm_state": 6,
                "cfg_rx_pm_state": 2,
                "cfg_tx_pm_state": 2,
            },
            ("pcie_controller", "data"): {
                "cfg_bus_number": 8,
                "cfg_max_payload": 2,
                "cfg_max_read_req": 3,
            },
            ("pcie_controller", "err"): {
                "cfg_err_cor_out": 1,
                "cfg_err_nonfatal_out": 1,
                "cfg_err_fatal_out": 1,
                "cfg_local_error_out": 5,
            },
            ("pcie", "sniffer"): {
                "write_address": 32,
                "sniffer_overflow": 1,
            },
        }

        self.csr_command = csr.CSRStorage(name="command", fields=[
            csr.CSRField(name="reset_pma", pulse=False, description="Write 1 to reset the PMA"),
            csr.CSRField(name="loopback", pulse=False, description="Enable near-end PMA loopback (needs reset!)"),
            csr.CSRField(name="autoneg", pulse=False, description="Enable 802.3 CL73 autonegotiation"),
        ])
        self.csr_autoneg_tx_0 = csr.CSRStorage(name="autoneg_0_tx", size=48, description="The autoneg page to send on lane 0")
        self.csr_autoneg_tx_1 = csr.CSRStorage(name="autoneg_1_tx", size=48, description="The autoneg page to send on lane 1")
        self.csr_autoneg_tx_2 = csr.CSRStorage(name="autoneg_2_tx", size=48, description="The autoneg page to send on lane 2")
        self.csr_autoneg_tx_3 = csr.CSRStorage(name="autoneg_3_tx", size=48, description="The autoneg page to send on lane 3")

        self.eyePollCommand = Signal(4)
        self.eyePollStatus = Signal(4)
        self.eyePollDone = Signal(4)
        self.csr_eye_poll = csr.CSR(4, "eye_poll")  # Write 1 to start, reads 1 until done
        self.comb += [
            self.csr_eye_poll.w.eq(self.eyePollStatus),
            self.eyePollCommand.eq(Mux(self.csr_eye_poll.re, self.csr_eye_poll.r, 0)),
        ]
        for i in range(4):
            self.sync += [
                If(self.eyePollCommand[i], self.eyePollStatus[i].eq(True)),
                If(self.eyePollDone[i], self.eyePollStatus[i].eq(False)),
            ]

        self.autonegRxCommand = Signal(4)
        self.autonegRxStatus = Signal(4)
        self.autonegRxDone = Signal(4)
        self.csr_autoneg_rx = csr.CSR(4, "autoneg_rx")  # Write 1 to start, reads 1 until done
        self.comb += [
            self.csr_autoneg_rx.w.eq(self.autonegRxStatus),
            self.autonegRxCommand.eq(Mux(self.csr_autoneg_rx.re, self.csr_autoneg_rx.r, 0)),
        ]
        for i in range(4):
            self.sync += [
                If(self.autonegRxCommand[i], self.autonegRxStatus[i].eq(True)),
                If(self.autonegRxDone[i], self.autonegRxStatus[i].eq(False)),
            ]

        self.csr_sniffer_start = csr.CSRStorage(name="sniffer_start", size=32, description="The start address of the sniffer DMA")
        self.csr_sniffer_end = csr.CSRStorage(name="sniffer_end", size=32, description="The end address of the sniffer DMA")

        counter_signals = {}
        counter_comb = []
        for (counter, size) in counters.items():
            signal = Signal(size)
            reg = csr.CSRStatus(name=f"counter_{counter}", size=size)
            self.__setattr__(f"counter_{counter}", signal)
            self.__setattr__(f"csr_counter_{counter}", reg)
            counter_signals[f"o_counters_{counter}"] = signal
            counter_comb.append(reg.status.eq(signal))

        status_signals = {}
        status_comb = []
        for ((component, category), items) in status.items():
            fields = []
            for (name, size) in items.items():
                signal = Signal(size)
                field = csr.CSRField(name=name, size=size)
                name = component+"_"+name if component else name
                assert not hasattr(self, f"sig_status_{name}")
                self.__setattr__(f"sig_status_{name}", signal)
                status_signals[f"o_status_{name}"] = signal
                status_comb.append(field.eq(signal))
                fields.append(field)
            self.__setattr__(f"csr_status_{category}", csr.CSRStatus(name=f"status_{category}", fields=fields))

        # No burst supported (for now)!
        self.drp_bus = wishbone.Interface(data_width=32, bursting=False)

        self.dma_bus = axi.AXILiteInterface(data_width=32, address_width=32)

        qsfp = Instance("QSFP",
            i_clk = ClockSignal("sys"),
            i_reset = ResetSignal("sys"),
            i_lane_clk = ClockSignal("gty"),

            o_dma_bus_aw_valid = self.dma_bus.aw.valid,
            i_dma_bus_aw_ready = self.dma_bus.aw.ready,
            o_dma_bus_aw_payload_addr = self.dma_bus.aw.addr,
            o_dma_bus_aw_payload_prot = self.dma_bus.aw.prot,
            o_dma_bus_w_valid = self.dma_bus.w.valid,
            i_dma_bus_w_ready = self.dma_bus.w.ready,
            o_dma_bus_w_payload_data = self.dma_bus.w.data,
            o_dma_bus_w_payload_strb = self.dma_bus.w.strb,
            i_dma_bus_b_valid = self.dma_bus.b.valid,
            o_dma_bus_b_ready = self.dma_bus.b.ready,
            i_dma_bus_b_payload_resp = self.dma_bus.b.resp,
            o_dma_bus_ar_valid = self.dma_bus.ar.valid,
            i_dma_bus_ar_ready = self.dma_bus.ar.ready,
            o_dma_bus_ar_payload_addr = self.dma_bus.ar.addr,
            o_dma_bus_ar_payload_prot = self.dma_bus.ar.prot,
            i_dma_bus_r_valid = self.dma_bus.r.valid,
            o_dma_bus_r_ready = self.dma_bus.r.ready,
            i_dma_bus_r_payload_data = self.dma_bus.r.data,
            i_dma_bus_r_payload_resp = self.dma_bus.r.resp,

            i_drp_bus_ADR = self.drp_bus.adr,
            i_drp_bus_CYC = self.drp_bus.cyc,
            i_drp_bus_STB = self.drp_bus.stb,
            i_drp_bus_WE = self.drp_bus.we,
            o_drp_bus_DAT_MOSI = self.drp_bus.dat_w,
            o_drp_bus_DAT_MISO = self.drp_bus.dat_r,
            o_drp_bus_ACK = self.drp_bus.ack,

            i_qsfp_refclk_p = pads_clock.p,
            i_qsfp_refclk_n = pads_clock.n,
            i_qsfp_rx_0_p = pads_serdes.rx_p[0],
            i_qsfp_rx_0_n = pads_serdes.rx_n[0],
            i_qsfp_rx_1_p = pads_serdes.rx_p[1],
            i_qsfp_rx_1_n = pads_serdes.rx_n[1],
            i_qsfp_rx_2_p = pads_serdes.rx_p[2],
            i_qsfp_rx_2_n = pads_serdes.rx_n[2],
            i_qsfp_rx_3_p = pads_serdes.rx_p[3],
            i_qsfp_rx_3_n = pads_serdes.rx_n[3],
            o_qsfp_tx_0_p = pads_serdes.tx_p[0],
            o_qsfp_tx_0_n = pads_serdes.tx_n[0],
            o_qsfp_tx_1_p = pads_serdes.tx_p[1],
            o_qsfp_tx_1_n = pads_serdes.tx_n[1],
            o_qsfp_tx_2_p = pads_serdes.tx_p[2],
            o_qsfp_tx_2_n = pads_serdes.tx_n[2],
            o_qsfp_tx_3_p = pads_serdes.tx_p[3],
            o_qsfp_tx_3_n = pads_serdes.tx_n[3],

            i_commands_nic_reset_pma = self.csr_command.fields.reset_pma,
            i_commands_nic_eye_poll = self.eyePollStatus,
            i_commands_nic_autoneg_rx = self.autonegRxStatus,
            i_commands_pcie_write_address_set = self.csr_sniffer_start.re,

            i_control_nic_autoneg = self.csr_command.fields.autoneg,
            i_control_nic_loopback = self.csr_command.fields.loopback,
            i_control_nic_autoneg_page_0 = self.csr_autoneg_tx_0.storage,
            i_control_nic_autoneg_page_1 = self.csr_autoneg_tx_1.storage,
            i_control_nic_autoneg_page_2 = self.csr_autoneg_tx_2.storage,
            i_control_nic_autoneg_page_3 = self.csr_autoneg_tx_3.storage,
            i_control_pcie_write_address = self.csr_sniffer_start.storage,
            i_control_pcie_write_address_end = self.csr_sniffer_end.storage,

            o_done_nic_eye_poll = self.eyePollDone,
            o_done_nic_autoneg_rx = self.autonegRxDone,

            i_pcie_refclk_p = pads_pcie.clk_p,
            i_pcie_refclk_n = pads_pcie.clk_n,
            i_pcie_rx_0_p = pads_pcie.rx_p[0],
            i_pcie_rx_0_n = pads_pcie.rx_n[0],
            i_pcie_rx_1_p = pads_pcie.rx_p[1],
            i_pcie_rx_1_n = pads_pcie.rx_n[1],
            i_pcie_rx_2_p = pads_pcie.rx_p[2],
            i_pcie_rx_2_n = pads_pcie.rx_n[2],
            i_pcie_rx_3_p = pads_pcie.rx_p[3],
            i_pcie_rx_3_n = pads_pcie.rx_n[3],
            o_pcie_tx_0_p = pads_pcie.tx_p[0],
            o_pcie_tx_0_n = pads_pcie.tx_n[0],
            o_pcie_tx_1_p = pads_pcie.tx_p[1],
            o_pcie_tx_1_n = pads_pcie.tx_n[1],
            o_pcie_tx_2_p = pads_pcie.tx_p[2],
            o_pcie_tx_2_n = pads_pcie.tx_n[2],
            o_pcie_tx_3_p = pads_pcie.tx_p[3],
            o_pcie_tx_3_n = pads_pcie.tx_n[3],
            i_pcie_reset_n = pads_pcie.rst_n,

            **counter_signals,
            **status_signals,
        )
        self.specials += qsfp
        comb = counter_comb + status_comb
        self.comb += comb

        platform.add_source(path / "hw" / "gen" / "synth" / "QSFP.v")
        platform.toolchain.pre_synthesis_commands.append(f'add_files -fileset constrs_1 "{path / "hw" / "gen" / "synth" / "QSFP.xdc"}"')
        platform.toolchain.pre_synthesis_commands.append("set_property SCOPED_TO_REF QSFP [get_files QSFP.xdc]")

        platform.add_source(path / "hw" / "Blackbox.v")
        platform.toolchain.pre_synthesis_commands.append(f'add_files -fileset constrs_1 "{path / "hw" / "Blackbox.tcl"}"')

class DDRMIG(LiteXModule):
    def __init__(self, platform, pads_ddr4, rst_clk: Signal, bus: axi.AXIInterface, async_ddr: bool) -> None:
        self.cd_sys  = ClockDomain("sys")
        self.cd_gty  = ClockDomain("gty")

        self.cd_rst = ClockDomain("rst", True)
        self.comb += self.cd_rst.clk.eq(rst_clk)
        self.rst = Signal()  # Can get asserted from SoC CSR register
        self.rst_sync = Signal()
        self.specials += MultiReg(self.rst, self.rst_sync, "rst")
        platform.add_false_path_constraints(self.cd_sys.clk, rst_clk)
        self.rst_pulse = Signal()
        self.sync.rst += [
            self.rst_pulse.eq(self.rst_sync & ~self.rst_pulse)
        ]

        clk100 = platform.request("clk100")

        def name_clock(name, net):
            platform.add_platform_command(f"create_generated_clock -name {name} [get_pins -of_objects [get_clocks -of_objects [get_nets {net}]]]")

        name_clock("sys_clk", "sys_clk")
        name_clock("gty_clk", "gty_clk")

        mig = Instance("ddr4_0",
            i_c0_sys_clk_p = clk100.p,
            i_c0_sys_clk_n = clk100.n,

            i_sys_rst = self.rst_pulse,

            o_addn_ui_clkout1 = self.cd_gty.clk,

            o_c0_ddr4_ui_clk = ClockSignal("sys"),
            o_c0_ddr4_ui_clk_sync_rst = ResetSignal("sys"),

            o_c0_ddr4_act_n = pads_ddr4.act_n,
            o_c0_ddr4_adr = pads_ddr4.adr,
            o_c0_ddr4_ba = pads_ddr4.ba,
            o_c0_ddr4_bg = pads_ddr4.bg,
            o_c0_ddr4_cke = pads_ddr4.cke,
            o_c0_ddr4_odt = pads_ddr4.odt,
            o_c0_ddr4_cs_n = pads_ddr4.cs_n,
            o_c0_ddr4_ck_t = pads_ddr4.clk_p,
            o_c0_ddr4_ck_c = pads_ddr4.clk_n,
            o_c0_ddr4_reset_n = pads_ddr4.reset_n,
            io_c0_ddr4_dm_dbi_n = pads_ddr4.dm,
            io_c0_ddr4_dq = pads_ddr4.dq,
            io_c0_ddr4_dqs_t = pads_ddr4.dqs_p,
            io_c0_ddr4_dqs_c = pads_ddr4.dqs_n,

            i_c0_ddr4_aresetn = True,

            i_c0_ddr4_s_axi_awid = bus.aw.id,
            i_c0_ddr4_s_axi_awaddr = bus.aw.addr,
            i_c0_ddr4_s_axi_awlen = bus.aw.len,
            i_c0_ddr4_s_axi_awsize = bus.aw.size,
            i_c0_ddr4_s_axi_awburst = bus.aw.burst,
            i_c0_ddr4_s_axi_awlock = bus.aw.lock,
            i_c0_ddr4_s_axi_awcache = bus.aw.cache,
            i_c0_ddr4_s_axi_awprot = bus.aw.prot,
            i_c0_ddr4_s_axi_awqos = bus.aw.qos,
            i_c0_ddr4_s_axi_awvalid = bus.aw.valid,
            o_c0_ddr4_s_axi_awready = bus.aw.ready,

            i_c0_ddr4_s_axi_wdata = bus.w.data,
            i_c0_ddr4_s_axi_wstrb = bus.w.strb,
            i_c0_ddr4_s_axi_wlast = bus.w.last,
            i_c0_ddr4_s_axi_wvalid = bus.w.valid,
            o_c0_ddr4_s_axi_wready = bus.w.ready,

            i_c0_ddr4_s_axi_bready = bus.b.ready,
            o_c0_ddr4_s_axi_bid = bus.b.id,
            o_c0_ddr4_s_axi_bresp = bus.b.resp,
            o_c0_ddr4_s_axi_bvalid = bus.b.valid,

            i_c0_ddr4_s_axi_arid = bus.ar.id,
            i_c0_ddr4_s_axi_araddr = bus.ar.addr,
            i_c0_ddr4_s_axi_arlen = bus.ar.len,
            i_c0_ddr4_s_axi_arsize = bus.ar.size,
            i_c0_ddr4_s_axi_arburst = bus.ar.burst,
            i_c0_ddr4_s_axi_arlock = bus.ar.lock,
            i_c0_ddr4_s_axi_arcache = bus.ar.cache,
            i_c0_ddr4_s_axi_arprot = bus.ar.prot,
            i_c0_ddr4_s_axi_arqos = bus.ar.qos,
            i_c0_ddr4_s_axi_arvalid = bus.ar.valid,
            o_c0_ddr4_s_axi_arready = bus.ar.ready,

            i_c0_ddr4_s_axi_rready = bus.r.ready,
            o_c0_ddr4_s_axi_rid = bus.r.id,
            o_c0_ddr4_s_axi_rdata = bus.r.data,
            o_c0_ddr4_s_axi_rresp = bus.r.resp,
            o_c0_ddr4_s_axi_rlast = bus.r.last,
            o_c0_ddr4_s_axi_rvalid = bus.r.valid,
        )
        self.specials += mig


class MT25QU128A(SpiNorFlashModule):

    manufacturer_id = SpiNorFlashManufacturerIDs.ST
    device_id = 0xbb18
    name = "mt25qu128a"

    total_size  =   16777216   # bytes
    page_size   =        256   # bytes
    total_pages =      65536

    supported_opcodes = [
        SpiNorFlashOpCodes.READ_1_1_1,
        SpiNorFlashOpCodes.PP_1_1_1,
        SpiNorFlashOpCodes.READ_1_1_1_FAST,
        SpiNorFlashOpCodes.READ_1_1_2,
        SpiNorFlashOpCodes.READ_1_2_2,
        SpiNorFlashOpCodes.PP_1_1_2,
        SpiNorFlashOpCodes.READ_1_1_4,
        SpiNorFlashOpCodes.PP_1_1_4,
        SpiNorFlashOpCodes.READ_1_4_4,
        SpiNorFlashOpCodes.PP_1_4_4,
    ]
    dummy_bits = 8

# BaseSoC ------------------------------------------------------------------------------------------

class BaseSoC(SoCCore):
    def add_qsfp(self, name, path, platform, pads_serdes, pads_clock, pads_pcie, pads_i2c):
        self.check_if_exists(name)
        qsfp = QSFP(path, platform, pads_serdes, pads_clock, pads_pcie)
        self.add_module(name=name, module=qsfp)

        drp_region = self.bus.add_region(f"{name}_drp", SoCRegion(
            origin = None,
            size   = 1024 * 4 * 16,  # 10-bit addr * 32-bit databus * 16 channels
            linker = False,
            cached = False,
        ))
        self.bus.add_slave(name=f"{name}_drp", slave=qsfp.drp_bus, region=drp_region)

        self.dma_bus.add_master(master=qsfp.dma_bus)

        i2c = I2CMaster(pads_i2c)
        self.add_module(name=f"{name}_i2c", module=i2c)
        self.csr.add(f"{name}_i2c")

    # Add SDRAM ------------------------------------------------------------------------------------
    def add_sdram_mig(self, platform, size_bytes):
        # Add SDRAM region.
        main_ram_region = SoCRegion(
            origin = self.mem_map.get("main_ram", None),
            size   = size_bytes,
            mode   = "rwx")
        self.bus.add_region("main_ram", main_ram_region)

        self.cpu.add_memory_buses(
            address_width = 32,
            data_width    = 256,
        )

        assert len(self.cpu.memory_buses) == 1
        mem_bus = self.cpu.memory_buses[0]
        self.crg = DDRMIG(platform, platform.request("ddram"), platform.request("clk50"), mem_bus, False)
        self.add_module(name="mig", module=self.crg)

    def add_ip(self, platform, path):
        platform.toolchain.pre_synthesis_commands.append(f'import_ip "{path}"')
        platform.toolchain.pre_synthesis_commands.append(f'generate_target all [get_ips "{path.stem}"]')

    def __init__(self,
        sys_clk_freq=100e6,
        cpu_clk_freq=None,
        with_ethernet   = False,
        eth_ip          = "192.168.1.50",
        remote_ip       = None,
        eth_dynamic_ip  = False,
        with_led_chaser = True,
        with_buttons    = True,
        with_pcie       = False,
        pcie_lanes      = 4,
        with_spi_flash  = True,
        **kwargs):

        gateware_path = Path(__file__).parent.parent.resolve()

        platform = tqtt_platform.Platform()

        ip_path = gateware_path / "xilinx" / "sources_1" / "ip"
        self.add_ip(platform, ip_path / "ddr4_0" / "ddr4_0.xci")
        self.add_ip(platform, ip_path / "pcie_1" / "pcie.xci")
        self.add_ip(platform, ip_path / "gty_qsfp_a" / "gty_qsfp_a.xci")
        self.add_ip(platform, ip_path / "gty_qsfp_b" / "gty_qsfp_b.xci")
        self.add_ip(platform, ip_path / "gty_qsfp_c" / "gty_qsfp_c.xci")
        self.add_ip(platform, ip_path / "gty_qsfp_d" / "gty_qsfp_d.xci")
        platform.add_source(gateware_path / "xilinx" / "sources_1" / "new" / "gty_common.v")

        platform.toolchain.pre_synthesis_commands.append("set_property PROCESSING_ORDER NORMAL [get_files {build_name}.xdc]")

        if kwargs.get("uart_name", "serial") == "serial":
            kwargs["uart_name"] = "uart0"

        # SoCCore ----------------------------------------------------------------------------------
        SoCCore.__init__(self, platform, sys_clk_freq, ident="LiteX SoC on TQTT-KU5P", **kwargs)
        if hasattr(self.cpu, "cpu_clk"):
            self.comb += self.cpu.cpu_clk.eq(self.crg.cd_cpu.clk)

        # DDR4 SDRAM -------------------------------------------------------------------------------
        self.add_sdram_mig(platform, 0x40000000)

        # Ethernet / Etherbone ---------------------------------------------------------------------
        if with_ethernet:
            clk = platform.request("eth_clocks")
            self.ethphy = LiteEthPHYGMIIMII(
                clock_pads = clk,
                pads = platform.request("eth"),
                clk_freq   = int(self.sys_clk_freq),)
            self.add_ethernet(phy=self.ethphy, dynamic_ip=eth_dynamic_ip, local_ip=eth_ip, remote_ip=remote_ip)

        # Leds -------------------------------------------------------------------------------------
        if with_led_chaser:
            self.leds = LedChaser(
                pads         = platform.request_all("user_led"),
                sys_clk_freq = sys_clk_freq)

        # Buttons ----------------------------------------------------------------------------------
        if with_buttons:
            self.buttons = GPIOIn(
                pads     = platform.request_all("user_btn"),
                with_irq = self.irq.enabled
            )

        # SPI Flash
        if with_spi_flash:
            spi_freq = 20e6
            module = MT25QU128A(SpiNorFlashOpCodes.READ_1_1_4)
            # Not sure if this is required to match what `add_spi_flash` does,
            # but best to be safe.
            divisor = math.ceil(sys_clk_freq/spi_freq)
            divisor += divisor % 2
            phy = LiteSPIXilinxUSPHY(module, default_divisor=divisor)
            self.add_spi_flash(mode="4x", module=module, phy=phy, clk_freq=spi_freq, with_master=True)

        self.add_qsfp("qsfp0", gateware_path / "dpu", platform, platform.request("qsfp"), platform.request("clk156p25"), platform.request("pcie_x4"), platform.request("qsfp_i2c"))

# Build --------------------------------------------------------------------------------------------

def main():
    from litex.build.parser import LiteXArgumentParser
    parser = LiteXArgumentParser(platform=tqtt_platform.Platform, description="LiteX SoC on TQTT-KU5P.")
    parser.add_target_argument("--sys-clk-freq",   default=100e6, type=float, help="System clock frequency.")
    parser.add_target_argument("--cpu-clk-freq",   default=None, type=float, help="CPU clock frequency.")
    parser.add_target_argument("--with-ethernet",  action="store_true",     help="Enable Ethernet support.")
    parser.add_target_argument("--with-spi-flash", action="store_true",     help="Enable memory-mapped SPI flash.")
    parser.add_target_argument("--eth-ip",         default="192.168.1.50",  help="Ethernet IP address.")
    parser.add_target_argument("--eth-dynamic-ip", action="store_true",     help="Enable dynamic Ethernet IP assignment.")
    parser.add_target_argument("--remote-ip",      default="192.168.1.100", help="Remote IP address of TFTP server.")
    args = parser.parse_args()

    soc = BaseSoC(
        sys_clk_freq   = args.sys_clk_freq,
        cpu_clk_freq   = args.cpu_clk_freq,
        with_ethernet  = args.with_ethernet,
        eth_ip         = args.eth_ip,
        eth_dynamic_ip = args.eth_dynamic_ip,
        remote_ip      = args.remote_ip,
        with_spi_flash = args.with_spi_flash,
        **parser.soc_argdict
    )
    builder = Builder(soc, **parser.builder_argdict)
    if args.build:
        builder.build(**parser.toolchain_argdict)

    if args.load:
        prog = soc.platform.create_programmer()
        prog.load_bitstream(builder.get_bitstream_filename(mode="sram"))

if __name__ == "__main__":
    main()
