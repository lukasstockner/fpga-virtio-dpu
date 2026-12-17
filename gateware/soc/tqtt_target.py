#!/usr/bin/env python3

from pathlib import Path
import math

from soc import tqtt_platform
from soc.dpu import DPU
from soc.ddrmig import DDRMIG

from litex.soc.integration.soc import SoCCore, SoCRegion
from litex.soc.cores import led, gpio, bitbang

from litespi.opcodes import SpiNorFlashOpCodes
from litespi.phy.generic import LiteSPIXilinxUSPHY

from liteeth.phy import LiteEthPHYGMIIMII

# BaseSoC ------------------------------------------------------------------------------------------

class BaseSoC(SoCCore):
    def add_dpu(self, name, path, platform, pads_serdes, pads_clock, pads_pcie, pads_i2c):
        self.check_if_exists(name)
        dpu = DPU(path, platform, pads_serdes, pads_clock, pads_pcie)
        self.add_module(name=name, module=dpu)

        region = self.bus.add_region(f"{name}", SoCRegion(
            origin = None,
            size   = 65536 * 4,  # 16-bit addr * 32-bit databus
            linker = False,
            cached = False,
        ))
        self.bus.add_slave(name=f"{name}", slave=dpu.soc_bus, region=region)

        self.dma_bus.add_master(master=dpu.dma_bus)

        i2c = bitbang.I2CMaster(pads_i2c)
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
        with_ethernet   = False,
        eth_ip          = "192.168.1.50",
        remote_ip       = None,
        tftp_port       = None,
        eth_dynamic_ip  = False,
        with_led_chaser = True,
        with_buttons    = True,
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
            if tftp_port:
                self.add_constant("TFTP_SERVER_PORT", tftp_port)

        # Leds -------------------------------------------------------------------------------------
        if with_led_chaser:
            self.leds = led.LedChaser(
                pads         = platform.request_all("user_led"),
                sys_clk_freq = sys_clk_freq)

        # Buttons ----------------------------------------------------------------------------------
        if with_buttons:
            self.buttons = gpio.GPIOIn(
                pads     = platform.request_all("user_btn"),
                with_irq = self.irq.enabled
            )

        # SPI Flash
        if with_spi_flash:
            spi_freq = 20e6
            module = tqtt_platform.MT25QU128A(SpiNorFlashOpCodes.READ_1_1_4)
            # Not sure if this is required to match what `add_spi_flash` does,
            # but best to be safe.
            divisor = math.ceil(sys_clk_freq/spi_freq)
            divisor += divisor % 2
            phy = LiteSPIXilinxUSPHY(module, default_divisor=divisor)
            self.add_spi_flash(mode="4x", module=module, phy=phy, clk_freq=spi_freq, with_master=True)

        self.add_spi_sdcard()

        self.add_dpu("dpu0", gateware_path / "dpu", platform, platform.request("qsfp"), platform.request("clk156p25"), platform.request("pcie_x4"), platform.request("qsfp_i2c"))

# Build --------------------------------------------------------------------------------------------

def main():
    from litex.build.parser import LiteXArgumentParser
    from litex.soc.integration.builder import Builder

    parser = LiteXArgumentParser(platform=tqtt_platform.Platform, description="LiteX SoC on TQTT-KU5P.")
    parser.add_target_argument("--sys-clk-freq",   default=100e6, type=float, help="System clock frequency.")
    parser.add_target_argument("--with-ethernet",  action="store_true",     help="Enable Ethernet support.")
    parser.add_target_argument("--with-spi-flash", action="store_true",     help="Enable memory-mapped SPI flash.")
    parser.add_target_argument("--eth-ip",         default="192.168.1.50",  help="Ethernet IP address.")
    parser.add_target_argument("--eth-dynamic-ip", action="store_true",     help="Enable dynamic Ethernet IP assignment.")
    parser.add_target_argument("--remote-ip",      default="192.168.1.100", help="Remote IP address of TFTP server.")
    parser.add_target_argument("--tftp-port",      default=69, type=int,    help="Remote port of TFTP server.")
    args = parser.parse_args()

    soc = BaseSoC(
        sys_clk_freq   = args.sys_clk_freq,
        with_ethernet  = args.with_ethernet,
        eth_ip         = args.eth_ip,
        eth_dynamic_ip = args.eth_dynamic_ip,
        remote_ip      = args.remote_ip,
        with_spi_flash = args.with_spi_flash,
        tftp_port      = args.tftp_port,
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
