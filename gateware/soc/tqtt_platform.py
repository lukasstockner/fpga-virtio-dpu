from litex.build.generic_platform import *
from litex.build.xilinx import XilinxUSPlatform, VivadoProgrammer

from litespi.spi_nor_flash_module import SpiNorFlashModule
from litespi.opcodes import SpiNorFlashOpCodes
from litespi.ids import SpiNorFlashManufacturerIDs

# IOs ----------------------------------------------------------------------------------------------
_io = [
    # 50MHz clock. Is 3.3V, but boards connects it to an 1.8V bank, which should be fine.
    ("clk50", 0, Pins("E18"), IOStandard("LVCMOS18")),
    ("clk100", 0, Subsignal("p", Pins("T24"), IOStandard("LVDS")), Subsignal("n", Pins("U24"), IOStandard("LVDS"))),
    ("clk156p25", 0, Subsignal("p", Pins("T7")), Subsignal("n", Pins("T6"))),

    # MT25QU128A SPI Flash
    # Accessed through STARTUPE3 on US+
    # (
    #     "spiflash",
    #     0,
    #     Subsignal("cs_n", Pins("AA12")),
    #     Subsignal("mosi", Pins("AD11")),
    #     Subsignal("miso", Pins("AC12")),
    #     Subsignal("wp",   Pins("AC11")),
    #     Subsignal("hold", Pins("AE11")),
    #     IOStandard("LVCMOS18"),
    # ),
    # (
    #     "spiflash4x",
    #     0,
    #     Subsignal("cs_n", Pins("AA12")),
    #     Subsignal("dq", Pins("AD11 AC12 AC11 AE11")),
    #     IOStandard("LVCMOS18"),
    # ),

    # SD Card
    (
        "sdcard",
        0,
        Subsignal("data", Pins("AF13 AE13 AF15 AF14"), Misc("PULLUP True")),
        Subsignal("cmd", Pins("AD15"), Misc("PULLUP True")),
        Subsignal("clk", Pins("AE15")),
        Misc("SLEW=FAST"),
        IOStandard("LVCMOS33"),
    ),

    # SD Card
    (
        "spisdcard",
        0,
        Subsignal("clk",  Pins("AE15")),
        Subsignal("mosi", Pins("AD15"), Misc("PULLUP True")),
        Subsignal("cs_n", Pins("AF14"), Misc("PULLUP True")),
        Subsignal("miso", Pins("AF13"), Misc("PULLUP True")),
        Misc("SLEW=FAST"),
        IOStandard("LVCMOS33"),
    ),
    # Buzzer
    ("beep", 0, Pins("W12"), IOStandard("LVCMOS33")),
    # DS18B20 Temperature sensor
    ("ds18b20", 0, Pins("W13"), IOStandard("LVCMOS33")),
    # MS5611 Pressure sensor
    (
        "ms5611",
        0,
        Subsignal("sclk", Pins("B11")),
        Subsignal("csb", Pins("B10")),
        Subsignal("sdi", Pins("C11")),
        Subsignal("sdo", Pins("A10")),
        IOStandard("LVCMOS33"),
    ),
    # TODO I2C
    # Leds
    ("user_led", 0, Pins("E16 E17 F15 D15 B16 D18 G15 E22"), IOStandard("LVCMOS18")),
    # Buttons
    ("user_btn", 0, Pins("T19 N22 N21 P19"), IOStandard("LVCMOS12")),
    # DIP-Switches
    ("user_sw", 0, Pins("N19 N23 R21 R20"), IOStandard("LVCMOS12")),
    # Serial
    ("uart0", 0, Subsignal("tx", Pins("G16")), Subsignal("rx", Pins("H16")), IOStandard("LVCMOS18")),
    ("uart1", 0, Subsignal("tx", Pins("G19")), Subsignal("rx", Pins("H17")), IOStandard("LVCMOS18")),
    # Fan
    ("fan", 0, Subsignal("pwm", Pins("E15")), Subsignal("fb", Pins("G17")), IOStandard("LVCMOS18")),
    # DDR4 SDRAM
    (
        "ddram",
        0,
        # Disabled due to different naming scheme on MIG DDR4
        # Subsignal(
        #     "a",
        #     Pins("P26 P25 R22 AA24 T23 W20 T22 W19 U21 P21 V22 U19 Y25 P20"),
        #     IOStandard("SSTL12_DCI"),
        # ),
        # Subsignal("ras_n", Pins("V26"), IOStandard("SSTL12_DCI")),
        # Subsignal("cas_n", Pins("U26"), IOStandard("SSTL12_DCI")),
        # Subsignal("we_n", Pins("Y23"), IOStandard("SSTL12_DCI")),
        # Subsignal("alert_n", Pins("R23"), IOStandard("SSTL12_DCI")),
        # Subsignal("par", Pins("U20"), IOStandard("SSTL12_DCI")),
        Subsignal(
            "adr",
            Pins("P26 P25 R22 AA24 T23 W20 T22 W19 U21 P21 V22 U19 Y25 P20 Y23 U26 V26"),
            IOStandard("SSTL12_DCI"),
        ),
        Subsignal("ba", Pins("U22 R26"), IOStandard("SSTL12_DCI")),
        Subsignal("bg", Pins("V21"), IOStandard("SSTL12_DCI")),
        Subsignal("cs_n", Pins("Y26"), IOStandard("SSTL12_DCI")),
        Subsignal("act_n", Pins("V19"), IOStandard("SSTL12_DCI")),
        Subsignal("dm", Pins("AE25 AE22 AD20 Y20"), IOStandard("POD12_DCI")),
        Subsignal(
            "dq",
            Pins(
                "AD24 AF24 AB26 AB24 AC24 AB25 AF25 AD25",
                "AD23 AE23 AD21 AC23 AC22 AE21 AB21 AC21",
                "AF17 AE17 AC19 AF18 AF19 AD19 AE16 AD16",
                "AB20 AB19 AA19 AA20 Y17 AA17 Y18 AA18",
            ),
            IOStandard("POD12_DCI"),
        ),
        Subsignal("dqs_p", Pins("AC26 AA22 AC18 AB17"), IOStandard("DIFF_POD12_DCI")),
        Subsignal("dqs_n", Pins("AD26 AB22 AD18 AC17"), IOStandard("DIFF_POD12_DCI")),
        Subsignal("clk_p", Pins("W25"), IOStandard("DIFF_SSTL12_DCI")),
        Subsignal("clk_n", Pins("W26"), IOStandard("DIFF_SSTL12_DCI")),
        Subsignal("cke", Pins("Y22"), IOStandard("SSTL12_DCI")),
        Subsignal("odt", Pins("AA25"), IOStandard("SSTL12_DCI")),
        Subsignal("reset_n", Pins("P23"), IOStandard("LVCMOS12")),
    ),
    # PCIe
    (
        "pcie_x1",
        0,
        Subsignal("rst_n", Pins("F22"), IOStandard("LVCMOS18")),
        Subsignal("clk_p", Pins("AB7")),
        Subsignal("clk_n", Pins("AB6")),
        Subsignal("rx_p", Pins("AB2")),
        Subsignal("rx_n", Pins("AB1")),
        Subsignal("tx_p", Pins("AC5")),
        Subsignal("tx_n", Pins("AC4")),
    ),
    (
        "pcie_x2",
        0,
        Subsignal("rst_n", Pins("F22"), IOStandard("LVCMOS18")),
        Subsignal("clk_p", Pins("AB7")),
        Subsignal("clk_n", Pins("AB6")),
        Subsignal("rx_p", Pins("AB2 AD2")),
        Subsignal("rx_n", Pins("AB1 AD1")),
        Subsignal("tx_p", Pins("AC5 AD7")),
        Subsignal("tx_n", Pins("AC4 AD6")),
    ),
    (
        "pcie_x4",
        0,
        Subsignal("rst_n", Pins("F22"), IOStandard("LVCMOS18")),
        Subsignal("clk_p", Pins("AB7")),
        Subsignal("clk_n", Pins("AB6")),
        Subsignal("rx_p", Pins("AB2 AD2 AE4 AF2")),
        Subsignal("rx_n", Pins("AB1 AD1 AE3 AF1")),
        Subsignal("tx_p", Pins("AC5 AD7 AE9 AF7")),
        Subsignal("tx_n", Pins("AC4 AD6 AE8 AF6")),
    ),
    # QSFP
    (
        "qsfp",
        0,
        Subsignal("tx_p", Pins("AA5 W5 U5 R5")),
        Subsignal("tx_n", Pins("AA4 W4 U4 R4")),
        Subsignal("rx_p", Pins("Y2 V2 T2 P2")),
        Subsignal("rx_n", Pins("Y1 V1 T1 P1")),
    ),
    # QSFP I2C (Custom mod!)
    ("qsfp_i2c", 0, Subsignal("scl", Pins("D9")), Subsignal("sda", Pins("D10")), IOStandard("LVCMOS33")),
    # RTL8211EG Ethernet GMII
    (
        "eth_clocks",
        0,
        Subsignal("tx", Pins("C13")),
        Subsignal("gtx", Pins("E13")),
        Subsignal("rx", Pins("D14")),
        IOStandard("LVCMOS33"),
    ),
    (
        "eth",
        0,
        # No MDC/MDIO :(
        Subsignal("rst_n", Pins("D13")),
        Subsignal("rx_dv", Pins("H12")),
        Subsignal("rx_data", Pins("F12 G14 G12 H14 J15 J14 H13 J13")),
        Subsignal("tx_en", Pins("F14")),
        Subsignal("tx_er", Pins("A14")),
        Subsignal("tx_data", Pins("E12 F13 C14 C12 B12 A12 A13 B14")),
        IOStandard("LVCMOS33"),
    ),
]

# Connectors ---------------------------------------------------------------------------------------
_connectors = [
    ("pmod0", "D10 D9 C9 E11 D11 E10 F9 F10"),  # LVCMOS33
    ("pmod1", "J10 J9 H9 G11 J11 H11 G10 G9"),  # LVCMOS33
    ("pmod2", "AA14 Y15 AC13 AD13 AB15 AA15 AD14 AC14"),  # LVCMOS33
    # LVCMOS18 (or 25 if J9 is modified) (with level shifter to 3.3V for pmod)
    ("pmod3", "K22 K23 M26 K25 M25 K26 L25 L24"),
]

# Platform -----------------------------------------------------------------------------------------


class Platform(XilinxUSPlatform):
    default_clk_name = "clk100"
    default_clk_period = 1e9 / 100e6

    def __init__(self, toolchain="vivado"):
        XilinxUSPlatform.__init__(self, "xcku5p-ffvb676-2-e", _io, _connectors, toolchain=toolchain)
        self.toolchain.bitstream_commands = \
            [
                "report_cdc -details -file {build_name}_cdc.rpt",
                "report_methodology -file {build_name}_methodology.rpt",
                "report_exceptions -verbose -file {build_name}_exeptions.rpt",
                "report_clock_interaction -file {build_name}_clock_interaction.rpt",
                "check_timing -verbose -file {build_name}_timing_check.rpt",
                "report_timing_summary -report_unconstrained -file {build_name}_timing_unconstrained.rpt",
                "report_timing -max_paths 10 -nworst 1 -input_pins -file {build_name}_timing_report.rpt",
                "write_debug_probes {build_name}.ltx",
             "set_property BITSTREAM.CONFIG.SPI_BUSWIDTH 4 [current_design]",
             "set_property BITSTREAM.CONFIG.CONFIGRATE 51.0 [current_design]",
             "set_property BITSTREAM.CONFIG.SPI_FALL_EDGE YES [current_design]",
             "set_property BITSTREAM.GENERAL.COMPRESS TRUE [current_design]",
             "set_property BITSTREAM.CONFIG.OVERTEMPSHUTDOWN ENABLE [current_design]",
             "set_property CONFIG_MODE SPIx4 [current_design]"]
        self.toolchain.additional_commands = \
            ["write_cfgmem -force -format bin -interface spix4 -size 16 "
             "-loadbit \"up 0x0 {build_name}.bit\" -file {build_name}.bin"]

    def create_programmer(self):
        return VivadoProgrammer()

    def do_finalize(self, fragment):
        XilinxUSPlatform.do_finalize(self, fragment)
        # self.add_period_constraint(self.lookup_request("clk100", loose=True), 10.0) # Is set by DDR4 MIG
        self.add_period_constraint(self.lookup_request("clk50", loose=True), 20.0)
        self.add_period_constraint(self.lookup_request("clk156p25", loose=True), 6.4)
        self.add_period_constraint(self.lookup_request("pcie_x4:clk_p", loose=True), 10.0)
        # DDR4 memory Internal Vref
        self.add_platform_command("set_property INTERNAL_VREF 0.84 [get_iobanks 66]")
        self.add_platform_command("set_property INTERNAL_VREF 0.84 [get_iobanks 67]")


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
