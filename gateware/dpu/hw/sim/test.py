from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

IDLE_BLOCK = (0b01, 0x000000000000001E)
ALIGNMENT_BLOCK = [(0b01, 0x00B8896F00477690), (0b01, 0x00193B0F00E6C4F0), (0b01, 0x00649A3A009B65C5), (0b01, 0x00C2865D003D79A2)]

def idleGenerator() -> Generator[tuple[int, int], None, None]:
    # i = 0x100
    # while True:
    #     yield (0b01, i)
    #     i += 1
    state = 0
    while True:
        (header, input) = IDLE_BLOCK
        output = 0
        for b in range(64):
            s38 = (state & (1 << 38)) != 0
            s57 = (state & (1 << 57)) != 0
            inBit = (input & (1 << b)) != 0
            outBit = inBit ^ s38 ^ s57
            state = ((state << 1) & 0x3ffffffffffffff) | (1 if outBit else 0)
            if outBit: output |= (1 << b)
        yield (header, output)

def buildSignal(skew: int, lane: int, signal: list[tuple[tuple[int, int], tuple[int, int], tuple[int, int], tuple[int, int]]]) -> Generator[tuple[int, int], None, None]:
    idle = idleGenerator()
    for _ in range(skew):
        yield IDLE_BLOCK
    i = 0
    while True:
        yield ALIGNMENT_BLOCK[lane]
        for _ in range(127):
            yield signal[i][lane]
            i += 1

async def driveRx(signal: Iterator[tuple[int, int]], validS, headerS, dataS, clkS):
    for (header, data) in signal:
        await FallingEdge(clkS)
        validS.value = 1
        headerS.value = header
        dataS.value = data

@cocotb.test()
async def test(dut):
    Clock(dut.clk50mhz, 20, 'ns').start()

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

    dut.tx_0_ready.value = 0
    dut.tx_1_ready.value = 0
    dut.tx_2_ready.value = 0
    dut.tx_3_ready.value = 0
    dut.rx_0_valid.value = 0
    dut.rx_1_valid.value = 0
    dut.rx_2_valid.value = 0
    dut.rx_3_valid.value = 0

    idleGen = idleGenerator()
    blockStream = [(next(idleGen), next(idleGen), next(idleGen), next(idleGen)) for _ in range(10000)]

    # Reset
    await FallingEdge(dut.clk50mhz)
    dut.reset.value = 1
    await FallingEdge(dut.clk50mhz)
    dut.reset.value = 0

    # Wait a bit
    for _ in range(100): await FallingEdge(dut.clk50mhz)

    # Clocks are ready
    dut.txClockActive.value = 1
    dut.rxClockActive_0.value = 1
    dut.rxClockActive_1.value = 1
    dut.rxClockActive_2.value = 1
    dut.rxClockActive_3.value = 1

    # Wait a bit
    for _ in range(100): await FallingEdge(dut.clk50mhz)

    # TX is ready
    dut.tx_0_ready.value = 1
    dut.tx_1_ready.value = 1
    dut.tx_2_ready.value = 1
    dut.tx_3_ready.value = 1

    # Wait a bit
    for _ in range(100): await FallingEdge(dut.clk50mhz)

    # We have block lock
    cocotb.start_soon(driveRx(buildSignal(80, 0, blockStream), dut.rx_0_valid, dut.rx_0_payload_header, dut.rx_0_payload_data, dut.rxClock_0))
    cocotb.start_soon(driveRx(buildSignal(84, 1, blockStream), dut.rx_1_valid, dut.rx_1_payload_header, dut.rx_1_payload_data, dut.rxClock_1))
    cocotb.start_soon(driveRx(buildSignal(100, 2, blockStream), dut.rx_2_valid, dut.rx_2_payload_header, dut.rx_2_payload_data, dut.rxClock_2))
    cocotb.start_soon(driveRx(buildSignal(90, 3, blockStream), dut.rx_3_valid, dut.rx_3_payload_header, dut.rx_3_payload_data, dut.rxClock_3))

    # See what happens
    for _ in range(10000): await FallingEdge(dut.txClock)
