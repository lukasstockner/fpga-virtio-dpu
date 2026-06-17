from typing import Generator, Iterator

import cocotb
from cocotb.triggers import FallingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

inputs = """# Blocks Action TerminateOctets TerminateQW ValidQW
# Regular
IIII 0 0 0 0
SDDD 0 0 0 3
DDDD 0 0 0 4
DDDT 2 4 3 4
ISDD 0 0 0 2
DDTI 2 4 2 3
IISD 0 0 0 1
DTII 2 4 1 2
IIIS 0 0 0 0
TIII 2 4 0 1

# Short gap
SDDD 0 0 0 3
DTSD 2 4 1 3
TIIS 2 4 0 1
DDTS 2 4 2 3
TSDD 2 4 0 3
DDDT 2 4 3 4

# Error/Ordered
IEIS 0 0 0 0
IOSD 1 0 0 1
TIOI 2 4 0 1
IOEO 0 0 0 0

# Too short
SDDT 0 0 0 0
SDDD 0 0 0 3
TIST 2 4 0 1
SDDD 0 0 0 3
TISE 2 4 0 1

# Invalid transitions
SSSS 0 0 0 0
SSSE 1 0 0 0
SSTT 0 0 0 0
STST 0 0 0 0
STSD 0 0 0 1
SDSD 1 0 0 1
SDOD 1 0 0 0

# Errors
SDDD 0 0 0 3
DDOI 1 0 0 0
SDDD 0 0 0 3
DDED 1 0 0 0
IIEI 0 0 0 0
IOII 0 0 0 0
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

        (blocks, action, tLen, tQW, vQW) = line.split(" ")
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

        action = int(action)
        tLen = int(tLen)
        tQW = int(tQW)
        vQW = int(vQW)
        assert dut.io_output_payload_existingAction.value == action
        assert dut.io_output_payload_terminateLength.value == tLen
        assert dut.io_output_payload_terminateQW.value == tQW
        assert dut.io_output_payload_validQWs.value == vQW
