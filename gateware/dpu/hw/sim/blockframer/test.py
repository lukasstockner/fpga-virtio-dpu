from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal
import random
import itertools

def prbs31(seed):
    code = seed
    while True:
        for i in range(32):
            next_bit = ~((code>>30) ^ (code>>27))&0x01
            code = ((code<<1) | next_bit) & 0xFFFFFFFF
        yield code & 0xff
        yield (code >> 8) & 0xff
        yield (code >> 16) & 0xff
        yield (code >> 24) & 0xff

def idleBlock():
    return (0x1E, 0b01)
def startBlock():
    return (0xD555555555555578, 0b01)
def dataBlock(prbs):
    data = next(prbs)
    data |= next(prbs) << 8
    data |= next(prbs) << 16
    data |= next(prbs) << 24
    data |= next(prbs) << 32
    data |= next(prbs) << 40
    data |= next(prbs) << 48
    data |= next(prbs) << 56
    return (data, 0b10)
def termBlock(b, prbs):
    data = 0
    if b == 0:
        return (data | 0x87, 0b01)
    data |= next(prbs) << 8
    if b == 1:
        return (data | 0x99, 0b01)
    data |= next(prbs) << 16
    if b == 2:
        return (data | 0xAA, 0b01)
    data |= next(prbs) << 24
    if b == 3:
        return (data | 0xB4, 0b01)
    data |= next(prbs) << 32
    if b == 4:
        return (data | 0xCC, 0b01)
    data |= next(prbs) << 40
    if b == 5:
        return (data | 0xD2, 0b01)
    data |= next(prbs) << 48
    if b == 6:
        return (data | 0xE1, 0b01)
    data |= next(prbs) << 56
    if b == 7:
        return (data | 0xFF, 0b01)
    assert False

def gen_payloads(prbs):
    for startB in range(4):
        for midF in range(1, 4):
            for endB in range(4):
                for endBytes in range(8):
                    b = [None, None, None, None]
                    for i in range(startB):
                        b[i] = idleBlock()
                    b[startB] = startBlock()
                    for i in range(startB+1, 4):
                        b[i] = dataBlock(prbs)
                    yield b

                    for j in range(midF):
                        yield [dataBlock(prbs) for _ in range(4)]

                    b = [None, None, None, None]
                    for i in range(endB):
                        b[i] = dataBlock(prbs)
                    b[endB] = termBlock(endBytes, prbs)
                    for i in range(endB+1, 4):
                        b[i] = idleBlock()
                    yield b

def gen_random_blocks(prbs):
    while True:
        bytelen = random.randint(64, 256)
        blockgap = random.randint(0, 8)
        yield startBlock()
        for _ in range(bytelen//8):
            yield dataBlock(prbs)
        yield termBlock(bytelen % 8, prbs)
        for _ in range(blockgap):
            yield idleBlock()
def gen_random_payloads(prbs):
    gen = gen_random_blocks(prbs)
    while True:
        yield [next(gen), next(gen), next(gen), next(gen)]

async def send_packets(dut):
    prbs = prbs31(0xdeadbeef)
    await FallingEdge(dut.clk)
    for block in itertools.chain(gen_payloads(prbs), gen_random_payloads(prbs)):
        # Simulate occasional stalls
        while random.random() < 0.05:
            dut.io_input_valid.value = False
            await FallingEdge(dut.clk)
        dut.io_input_valid.value = True
        for i in range(4):
            getattr(dut, f"io_input_payload_{i}_data").value = block[i][0]
            getattr(dut, f"io_input_payload_{i}_header").value = block[i][1]
        await FallingEdge(dut.clk)

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 10, 'ns').start()
    Clock(dut.output_clk, 7, 'ns').start()

    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    dut.output_reset.value = 1
    await FallingEdge(dut.clk)
    await FallingEdge(dut.clk)
    await FallingEdge(dut.clk)
    dut.reset.value = 0
    dut.output_reset.value = 0

    cocotb.start_soon(send_packets(dut))

    prbs = prbs31(0xdeadbeef)

    isFirst = True
    expectedLength = 0
    length = 0
    n = 0
    while True:
        await FallingEdge(dut.output_clk)
        # No stalls in the middle of a packet!
        assert not dut.io_output_ready.value or isFirst or dut.io_output_valid.value
        if dut.io_output_ready.value and dut.io_output_valid.value:
            if isFirst:
                expectedLength = dut.io_output_payload_fragment_length.value.to_unsigned()
                # Skip padding
                start = 32-(expectedLength % 32) if (expectedLength % 32) else 0
            else:
                assert expectedLength == dut.io_output_payload_fragment_length.value.to_unsigned()
                start = 0

            data = dut.io_output_payload_fragment_data.value.to_unsigned()
            last = dut.io_output_payload_last.value
            for i in range(start, 32):
                assert (data >> (8*i)) & 0xFF == next(prbs)
            length += 32-start

            if last:
                assert dut.io_output_payload_fragment_good.value
                assert length == expectedLength
                length = 0
                isFirst = True
            else:
                isFirst = False
            dut.io_output_ready.value = False
        if random.random() < 0.95:
            dut.io_output_ready.value = True

        if n % 1000 == 0:
            print(n)
        n += 1
