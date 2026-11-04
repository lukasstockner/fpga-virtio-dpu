from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal
import random
import itertools
import zlib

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

def gen_packets():
    prbs = prbs31(0xdeadbeef)
    while True:
        do_corrupt = next(prbs) < 0x10000000
        length = random.randint(64, 128)
        data = bytearray(next(prbs) for _ in range(length - 4))
        data += zlib.crc32(data).to_bytes(4, 'little')
        if do_corrupt:
            data[1] ^= 0x01
        padLength = (32 - (len(data) % 32)) % 32
        data = bytearray(0x00 for _ in range(padLength)) + data
        yield (padLength, [data[i:i+32] for i in range(0, length, 32)])

async def send_packets(dut):
    await FallingEdge(dut.clk)
    for (padLength, fragments) in gen_packets():
        dut.io_padLength.value = padLength
        for i, data in enumerate(fragments):
            # Simulate occasional stalls
            while random.random() < 0.05:
                dut.io_inPackets_valid.value = False
                await FallingEdge(dut.clk)
            dut.io_inPackets_payload_fragment.value = cocotb.types.LogicArray.from_bytes(data, byteorder='little')
            dut.io_inPackets_payload_last.value = (i+1) == len(fragments)
            dut.io_inPackets_valid.value = True
            await FallingEdge(dut.clk)

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 10, 'ns').start()
    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    await FallingEdge(dut.clk)
    dut.reset.value = 0

    await FallingEdge(dut.clk)

    cocotb.start_soon(send_packets(dut))

    prbs = prbs31(0xdeadbeef)

    n = 0
    do_corrupt = next(prbs) < 0x10000000
    while True:
        await FallingEdge(dut.clk)
        if dut.io_outPackets_valid.value:
            data = dut.io_outPackets_payload_fragment.value.to_bytes(byteorder='little')
            if dut.io_outPackets_payload_last.value:
                data = data[0:32-dut.io_outPadLength.value.to_unsigned()]
                assert dut.io_outValid.value != do_corrupt
            for byte in data:
                assert do_corrupt or byte == next(prbs)
            if dut.io_outPackets_payload_last.value:
                do_corrupt = next(prbs) < 0x10000000

        if n % 1000 == 0:
            print(n)
        n += 1
