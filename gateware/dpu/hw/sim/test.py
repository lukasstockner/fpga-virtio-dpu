from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

@cocotb.test()
async def test(dut):
    Clock(dut.txClock, Decimal('6.4'), 'ns').start()
    Clock(dut.rxClock_0, Decimal('6.4'), 'ns').start()
    Clock(dut.rxClock_1, Decimal('6.4'), 'ns').start()
    Clock(dut.rxClock_2, Decimal('6.4'), 'ns').start()
    Clock(dut.rxClock_3, Decimal('6.4'), 'ns').start()

    dut.txClockActive.value = 0
    dut.rxClockActive_0.value = 0
    dut.rxClockActive_1.value = 0
    dut.rxClockActive_2.value = 0
    dut.rxClockActive_3.value = 0

    # Wait a bit
    for _ in range(100): await FallingEdge(dut.txClock)

    # Clocks are ready
    dut.txClockActive.value = 1
    dut.rxClockActive_0.value = 1
    dut.rxClockActive_1.value = 1
    dut.rxClockActive_2.value = 1
    dut.rxClockActive_3.value = 1

    # Wait a bit
    for _ in range(100): await FallingEdge(dut.txClock)

    # Wait a bit
    for _ in range(100): await FallingEdge(dut.txClock)

    # Allow packets
    dut.otherBlocks_ready.value = 1

    # See what happens
    for _ in range(100000): await FallingEdge(dut.txClock)
