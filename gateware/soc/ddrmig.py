from migen.fhdl.structure import ClockDomain, ClockSignal, ResetSignal, Signal
from migen.fhdl.specials import Instance
from migen.genlib.cdc import MultiReg

from litex.gen import LiteXModule
from litex.soc.interconnect import axi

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
