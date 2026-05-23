from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

@cocotb.test()
async def test(dut):
    dut.clear.value = 0
    dut.startPointer.value = 0
    dut.bus_cyc.value = 0
    dut.bus_stb.value = 0
    dut.bus_we.value = 0
    dut.bus_sel.value = 0
    dut.bus_adr.value = 0
    dut.bus_dat_w.value = 0

    Clock(dut.clk, 10, 'ns').start()
    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    await FallingEdge(dut.clk)
    dut.reset.value = 0

    # Wait a bit
    for _ in range(1000): await FallingEdge(dut.clk)

    dut.bus_sel.value = 0xf

    for i in range(1000):
        for j in range(300):
            await FallingEdge(dut.clk)
            dut.bus_cyc.value = 1
            dut.bus_stb.value = 1
            dut.bus_adr.value = i*300+j
            await FallingEdge(dut.clk)
            dut.bus_cyc.value = 0
            dut.bus_stb.value = 0
        dut.startPointer.value = i
