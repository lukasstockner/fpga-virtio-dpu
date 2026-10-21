from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

inputs = """#
# Blocks Abort Terminate TPos TBytes Start SPos
#
# Regular
IIII N N - - N -
SDDD N N - - Y 0
DDDD N N - - N -
DDDT N Y 3 4 N -
ISDD N N - - Y 1
DDTI N Y 2 4 N -
IISD N N - - Y 2
DTII N Y 1 4 N -
IIIS N N - - Y 3
TIII N Y 0 4 N -

# Short gap
SDDD N N - - Y 0
DTSD N Y 1 4 Y 2
TIIS N Y 0 4 Y 3
DDTS N Y 2 4 Y 3
TSDD N Y 0 4 Y 1
DDDT N Y 3 4 N -

# Error/Ordered
IEIS N N - - Y 3
IOSD Y N - - Y 2
TIOI N Y 0 4 N -
IOEO N N - - N -

# Too short
SDDT N N - - N -
SDDD N N - - Y 0
TIST N Y 0 4 N -
SDDD N N - - Y 0
TISE N Y 0 4 N -
IIII N N - - N -

# Invalid transitions
SSSS N N - - Y 3
SSSE Y N - - N -
SSTT N N - - N -
STST N N - - N -
STSD N N - - Y 2
SDSD Y N - - Y 2
SDOD Y N - - N -

# Errors
SDDD N N - - Y 0
DDOI Y N - - N -
SDDD N N - - Y 0
DDED Y N - - N -
IIEI N N - - N -
IOII N N - - N -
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
        (blocks, Abort, Terminate, TPos, TBytes, Start, SPos) = line.split(" ")
        assert len(blocks) == 4

        await FallingEdge(dut.clk)
        dut.io_input_valid.value = 1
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

        await FallingEdge(dut.clk)
        dut.io_output_ready.value = 1

        await FallingEdge(dut.clk)
        dut.io_input_valid.value = 0
        dut.io_output_ready.value = 0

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
