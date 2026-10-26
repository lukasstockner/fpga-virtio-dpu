import functools
from typing import Generator, Iterator
import logging

import cocotb
from cocotb.triggers import FallingEdge, RisingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

from cocotbext.axi import AxiStreamBus, AddressSpace, MemoryRegion, Pool
from cocotbext.pcie.core.caps import MsiCapability
from cocotbext.pcie.core.caps.common import PciCapId, PciCap
from cocotbext.pcie.core import RootComplex
from cocotbext.pcie.core.pci import PciDevice
from cocotbext.pcie.xilinx.us import UltraScalePlusPcieDevice, UltraScalePlusPcieFunction

log = logging.getLogger("test")

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 10, 'ns').start()

    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    await Timer(1, 'us')
    await FallingEdge(dut.clk)
    dut.reset.value = 0

    for _ in range(5000):
        await FallingEdge(dut.clk)

    assert dut.io_status_block_lock.value == 1
    assert dut.io_status_page_lock.value == 1
