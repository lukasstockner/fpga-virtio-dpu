from migen.fhdl.structure import ClockSignal, ResetSignal, Signal, If, Mux
from migen.fhdl.specials import Instance

from litex.gen import LiteXModule

from litex.soc.interconnect import csr, wishbone, axi

class DPU(LiteXModule):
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
            ("pcie_sniffer", "sniffer"): {
                "ring_write": 32,
                "timer": 48,
            },
        }

        self.csr_control = csr.CSRStorage(name="control", fields=[
            csr.CSRField(name="reset_pma", pulse=False, description="Write 1 to reset the PMA"),
            csr.CSRField(name="loopback", pulse=False, description="Enable near-end PMA loopback (needs reset!)"),
            csr.CSRField(name="autoneg", pulse=False, description="Enable 802.3 CL73 autonegotiation"),
            csr.CSRField(name="oprom", pulse=False, description="Enable PCIe option ROM on PF 0"),
            csr.CSRField(name="sniffer", pulse=False, description="Enable the PCIe TLP sniffer"),
        ])
        self.csr_autoneg_tx_0 = csr.CSRStorage(name="autoneg_0_tx", size=48, description="The autoneg page to send on lane 0")
        self.csr_autoneg_tx_1 = csr.CSRStorage(name="autoneg_1_tx", size=48, description="The autoneg page to send on lane 1")
        self.csr_autoneg_tx_2 = csr.CSRStorage(name="autoneg_2_tx", size=48, description="The autoneg page to send on lane 2")
        self.csr_autoneg_tx_3 = csr.CSRStorage(name="autoneg_3_tx", size=48, description="The autoneg page to send on lane 3")

        self.eyePollCommand = Signal(4)
        self.eyePollStatus = Signal(4)
        self.eyePollDone = Signal(4)
        self.csr_eye_poll = csr.CSR(4, "eye_poll")  # Write 1 to start, reads 1 until done
        self.comb += self.csr_eye_poll.w.eq(self.eyePollStatus)
        self.comb += self.eyePollCommand.eq(Mux(self.csr_eye_poll.re, self.csr_eye_poll.r, 0))
        for i in range(4):
            self.sync += If(self.eyePollCommand[i], self.eyePollStatus[i].eq(True))
            self.sync += If(self.eyePollDone[i], self.eyePollStatus[i].eq(False))

        self.autonegRxCommand = Signal(4)
        self.autonegRxStatus = Signal(4)
        self.autonegRxDone = Signal(4)
        self.csr_autoneg_rx = csr.CSR(4, "autoneg_rx")  # Write 1 to start, reads 1 until done
        self.comb += self.csr_autoneg_rx.w.eq(self.autonegRxStatus)
        self.comb += self.autonegRxCommand.eq(Mux(self.csr_autoneg_rx.re, self.csr_autoneg_rx.r, 0))
        for i in range(4):
            self.sync += If(self.autonegRxCommand[i], self.autonegRxStatus[i].eq(True))
            self.sync += If(self.autonegRxDone[i], self.autonegRxStatus[i].eq(False))

        self.csr_sniffer_start = csr.CSRStorage(name="sniffer_start", size=32, description="The start address of the sniffer DMA")
        self.csr_sniffer_end = csr.CSRStorage(name="sniffer_end", size=32, description="The end address of the sniffer DMA")
        self.csr_sniffer_read = csr.CSRStorage(name="sniffer_read", size=32, description="The read address of the sniffer DMA")

        counter_signals = {}
        for (counter, size) in counters.items():
            signal = Signal(size)
            reg = csr.CSRStatus(name=f"counter_{counter}", size=size)
            self.__setattr__(f"counter_{counter}", signal)
            self.__setattr__(f"csr_counter_{counter}", reg)
            counter_signals[f"o_counters_{counter}"] = signal
            self.comb += reg.status.eq(signal)

        status_signals = {}
        for ((component, category), items) in status.items():
            fields = []
            for (name, size) in items.items():
                signal = Signal(size)
                field = csr.CSRField(name=name, size=size)
                name = component+"_"+name if component else name
                assert not hasattr(self, f"sig_status_{name}")
                self.__setattr__(f"sig_status_{name}", signal)
                status_signals[f"o_status_{name}"] = signal
                self.comb += field.eq(signal)
                fields.append(field)
            self.__setattr__(f"csr_status_{category}", csr.CSRStatus(name=f"status_{category}", fields=fields))

        # No burst supported (for now)!
        self.soc_bus = wishbone.Interface(data_width=32, adr_width=16, bursting=False)

        self.dma_bus = axi.AXILiteInterface(data_width=32, address_width=32)

        self += Instance("DPU",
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

            i_soc_bus_ADR = self.soc_bus.adr,
            i_soc_bus_CYC = self.soc_bus.cyc,
            i_soc_bus_STB = self.soc_bus.stb,
            i_soc_bus_SEL = self.soc_bus.sel,
            i_soc_bus_WE = self.soc_bus.we,
            o_soc_bus_DAT_MOSI = self.soc_bus.dat_w,
            o_soc_bus_DAT_MISO = self.soc_bus.dat_r,
            o_soc_bus_ACK = self.soc_bus.ack,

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

            i_commands_nic_reset_pma = self.csr_control.fields.reset_pma,
            i_commands_nic_eye_poll = self.eyePollStatus,
            i_commands_nic_autoneg_rx = self.autonegRxStatus,

            i_control_nic_autoneg = self.csr_control.fields.autoneg,
            i_control_nic_loopback = self.csr_control.fields.loopback,
            i_control_nic_autoneg_page_0 = self.csr_autoneg_tx_0.storage,
            i_control_nic_autoneg_page_1 = self.csr_autoneg_tx_1.storage,
            i_control_nic_autoneg_page_2 = self.csr_autoneg_tx_2.storage,
            i_control_nic_autoneg_page_3 = self.csr_autoneg_tx_3.storage,
            i_control_pcie_oprom_enable = self.csr_control.fields.oprom,
            i_control_pcie_sniffer_enable = self.csr_control.fields.sniffer,
            i_control_pcie_sniffer_ring_start = self.csr_sniffer_start.storage,
            i_control_pcie_sniffer_ring_end = self.csr_sniffer_end.storage,
            i_control_pcie_sniffer_ring_read = self.csr_sniffer_read.storage,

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

        platform.add_source(path / "hw" / "gen" / "synth" / "DPU.v")
        platform.toolchain.pre_synthesis_commands.append(f'add_files -fileset constrs_1 "{path / "hw" / "gen" / "synth" / "DPU.xdc"}"')
        platform.toolchain.pre_synthesis_commands.append("set_property SCOPED_TO_REF DPU [get_files DPU.xdc]")

        platform.add_source(path / "hw" / "Blackbox.v")
        platform.toolchain.pre_synthesis_commands.append(f'add_files -fileset constrs_1 "{path / "hw" / "Blackbox.tcl"}"')
