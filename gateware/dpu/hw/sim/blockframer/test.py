from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal
import random
import itertools

def prbs31(seed):
    v = 1
    while True:
        yield v
        v = (v + 1) & 0xFF
    code = seed
    while True:
        for i in range(32):
            next_bit = ~((code>>30) ^ (code>>27))&0x01
            code = ((code<<1) | next_bit) & 0xFFFFFFFF
        yield code & 0xff
        yield (code >> 8) & 0xff
        yield (code >> 16) & 0xff
        yield (code >> 24) & 0xff

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 10, 'ns').start()
    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    await FallingEdge(dut.clk)
    dut.reset.value = 0

    await FallingEdge(dut.clk)

    sendStream = prbs31(0xdeadbeef)
    recvStream = prbs31(0xdeadbeef)

    def idleBlock():
        return (0x1E, 0b01)
    def startBlock():
        return (0xD555555555555578, 0b01)
    def dataBlock():
        data = next(sendStream)
        data |= next(sendStream) << 8
        data |= next(sendStream) << 16
        data |= next(sendStream) << 24
        data |= next(sendStream) << 32
        data |= next(sendStream) << 40
        data |= next(sendStream) << 48
        data |= next(sendStream) << 56
        return (data, 0b10)
    def termBlock(b):
        data = 0
        if b == 0:
            return (data | 0x87, 0b01)
        data |= next(sendStream) << 8
        if b == 1:
            return (data | 0x99, 0b01)
        data |= next(sendStream) << 16
        if b == 2:
            return (data | 0xAA, 0b01)
        data |= next(sendStream) << 24
        if b == 3:
            return (data | 0xB4, 0b01)
        data |= next(sendStream) << 32
        if b == 4:
            return (data | 0xCC, 0b01)
        data |= next(sendStream) << 40
        if b == 5:
            return (data | 0xD2, 0b01)
        data |= next(sendStream) << 48
        if b == 6:
            return (data | 0xE1, 0b01)
        data |= next(sendStream) << 56
        if b == 7:
            return (data | 0xFF, 0b01)
        assert False

    blocks = []
    for startB in range(4):
        for midF in range(1, 4):
            for endB in range(4):
                for endBytes in range(8):
                    b = [None, None, None, None]
                    for i in range(startB):
                        b[i] = idleBlock()
                    b[startB] = startBlock()
                    for i in range(startB+1, 4):
                        b[i] = dataBlock()
                    blocks.append(b)

                    for j in range(midF):
                        blocks.append([dataBlock() for _ in range(4)])

                    b = [None, None, None, None]
                    for i in range(endB):
                        b[i] = dataBlock()
                    b[endB] = termBlock(endBytes)
                    for i in range(endB+1, 4):
                        b[i] = idleBlock()
                    blocks.append(b)

    def make_blocks():
        while True:
            bytelen = random.randint(64, 256)
            blockgap = random.randint(0, 8)
            yield startBlock()
            for _ in range(bytelen//8):
                yield dataBlock()
            yield termBlock(bytelen % 8)
            for _ in range(blockgap):
                yield idleBlock()
    def make_block_lane():
        gen = make_blocks()
        while True:
            yield [next(gen), next(gen), next(gen), next(gen)]

    dut.io_input_valid.value = 1
    isFirst = True
    for n, block in enumerate(itertools.chain(blocks, make_block_lane())):
        for i in range(4):
            getattr(dut, f"io_input_payload_{i}_data").value = block[i][0]
            getattr(dut, f"io_input_payload_{i}_header").value = block[i][1]
        await FallingEdge(dut.clk)

        if dut.io_output_valid.value:
            padLen = dut.io_padLength.value.to_unsigned()
            data = dut.io_output_payload_fragment.value.to_unsigned()
            last = dut.io_output_payload_last.value
            for i in range(padLen if isFirst else 0, 32):
                assert (data >> (8*i)) & 0xFF == next(recvStream)
            isFirst = last

        if n % 1000 == 0:
            print(n)
