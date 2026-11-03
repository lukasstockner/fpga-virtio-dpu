from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

inputs = """#
# Blocks Abort Terminate TPos TBytes Start SPos SInPkt InPkt
#
# Regular
IIII N N - - N - N N
SDDD N N - - Y 0 N Y
DDDD N N - - N - Y Y
DDDT N Y 3 4 N - Y N
ISDD N N - - Y 1 N Y
DDTI N Y 2 4 N - Y N
IISD N N - - Y 2 N Y
DTII N Y 1 4 N - Y N
IIIS N N - - Y 3 N Y
TIII N Y 0 4 N - Y N

# Short gap
SDDD N N - - Y 0 N Y
DTSD N Y 1 4 Y 2 Y Y
TIIS N Y 0 4 Y 3 Y Y
DDTS N Y 2 4 Y 3 Y Y
TSDD N Y 0 4 Y 1 Y Y
DDDT N Y 3 4 N - Y N

# Error/Ordered
IEIS N N - - Y 3 N Y
IOSD Y N - - Y 2 Y Y
TIOI N Y 0 4 N - Y N
IOEO N N - - N - N N

# Too short
SDDT N N - - N - N N
SDDD N N - - Y 0 N Y
TIST N Y 0 4 N - Y N
SDDD N N - - Y 0 N Y
TISE N Y 0 4 N - Y N
IIII N N - - N - N N

# Invalid transitions
SSSS N N - - Y 3 N Y
SSSE Y N - - N - Y N
SSTT N N - - N - N N
STST N N - - N - N N
STSD N N - - Y 2 N Y
SDSD Y N - - Y 2 Y Y
SDOD Y N - - N - Y N

# Errors
SDDD N N - - Y 0 N Y
DDOI Y N - - N - Y N
SDDD N N - - Y 0 N Y
DDED Y N - - N - Y N
IIEI N N - - N - N N
IOII N N - - N - N N
"""

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 10, 'ns').start()
    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    await FallingEdge(dut.clk)
    dut.reset.value = 0

    for line in inputs.splitlines(False):
        if line.startswith("#"): continue
        if not line: continue

        print(line)
        (blocks, Abort, Terminate, TPos, TBytes, Start, SPos, SInPkt, InPkt) = line.split(" ")
        assert len(blocks) == 4

        for i in range(4):
            s = blocks[i]
            if s == 'I':
                data = 0x1E
                header = 0b01
            elif s == 'S':
                data = 0xD555555555555578
                header = 0b01
            elif s == 'D':
                data = 0x1AC0CAC0EFBEADDE
                header = 0b10
            elif s == 'T':
                data = 0x0000001AACCCF0CC
                header = 0b01
            elif s == 'O':
                data = 0x000000000200004B
                header = 0b01
            else:
                data = 0x0123456789ABCDEF
                header = 0b00
            getattr(dut, f"io_input_payload_{i}_data").value = data
            getattr(dut, f"io_input_payload_{i}_header").value = header

        dut.io_input_valid.value = 1
        await FallingEdge(dut.clk)

        # Abort Terminate TPos TBytes Start SPos
        toBool = {'N': False, 'Y': True}
        assert dut.io_output_payload_abort.value == toBool[Abort]
        assert dut.io_output_payload_terminate.value == toBool[Terminate]
        if toBool[Terminate]:
            assert dut.io_output_payload_terminateLastBlockPos.value == int(TPos)
            assert dut.io_output_payload_terminateLastBlockBytes.value == int(TBytes)
        assert dut.io_output_payload_start.value == toBool[Start]
        if toBool[Start]:
            assert dut.io_output_payload_startFirstBlockPos.value == int(SPos)
        assert dut.io_output_payload_startedInPacket.value == toBool[SInPkt]
        assert dut.io_output_payload_inPacket.value == toBool[InPkt]
