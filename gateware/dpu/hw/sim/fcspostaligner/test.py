import cocotb
import cocotb.types
from cocotb.triggers import RisingEdge
from cocotb.clock import Clock
import random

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

def gen_packets():
    prbs = prbs31(0xdeadbeef)
    while True:
        is_bad = next(prbs) < 0x10000000
        fcs = (next(prbs) << 24) | (next(prbs) << 16) | (next(prbs) << 8) | next(prbs)
        length = random.randint(64, 128)
        padLength = (32 - (length % 32)) % 32
        data = bytes([0] * padLength) + bytes(next(prbs) for _ in range(length))
        yield (length, fcs, is_bad, [data[i:i+32] for i in range(0, len(data), 32)])

async def send_packets(dut):
    await RisingEdge(dut.clk)
    for (length, fcs, is_bad, fragments) in gen_packets():
        # Simulate occasional stalls (only between packets)
        while random.random() < 0.75:
            dut.io_input_valid.value = False
            await RisingEdge(dut.clk)
        dut.io_input_valid.value = True

        dut.io_input_payload_fragment_length.value = length
        dut.io_inputFCS.value = fcs
        for i, data in enumerate(fragments):
            dut.io_input_payload_fragment_data.value = cocotb.types.LogicArray.from_bytes(data, byteorder='little')
            if i+1 == len(fragments):
                dut.io_input_payload_last.value = True
                dut.io_input_payload_fragment_good.value = not is_bad
            else:
                dut.io_input_payload_last.value = False
            # Wait for transaction
            while True:
                await RisingEdge(dut.clk)
                if dut.io_input_ready.value: break

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 10, 'ns').start()
    # Reset
    await RisingEdge(dut.clk)
    dut.reset.value = 1
    await RisingEdge(dut.clk)
    dut.reset.value = 0

    await RisingEdge(dut.clk)

    cocotb.start_soon(send_packets(dut))

    prbs = prbs31(0xdeadbeef)

    n = 0
    is_bad = next(prbs) < 0x10000000
    fcs = (next(prbs) << 24) | (next(prbs) << 16) | (next(prbs) << 8) | next(prbs)
    packet = bytearray()
    expected_length = None
    is_first = True
    while True:
        # Simulate occasional backpressure
        while random.random() < 0.05:
            dut.io_output_ready.value = False
            await RisingEdge(dut.clk)
        dut.io_output_ready.value = True
        await RisingEdge(dut.clk)

        # No stalls in the middle of a packet!
        assert is_first or dut.io_output_valid.value
        while not dut.io_output_valid.value:
            await RisingEdge(dut.clk)

        # Check length
        length = dut.io_output_payload_fragment_length.value.to_unsigned()
        if is_first:
            expected_length = length
        else:
            assert length == expected_length

        # Append data
        data = dut.io_output_payload_fragment_data.value.to_bytes(byteorder='little')
        effective_length = length + 8
        if dut.io_output_payload_last.value and effective_length % 32:
            # Skip padding
            packet += data[0 : effective_length % 32]
        else:
            packet += data

        # Check good flag
        if dut.io_output_payload_last.value:
            assert dut.io_output_payload_fragment_good.value != is_bad
        # Check data
        if dut.io_output_payload_last.value:
            for byte in packet[8:-4]:
                assert byte == next(prbs)
            assert int.from_bytes(packet[-4:], 'little') == fcs

        # Set up next packet
        if dut.io_output_payload_last.value:
            is_bad = next(prbs) < 0x10000000
            fcs = (next(prbs) << 24) | (next(prbs) << 16) | (next(prbs) << 8) | next(prbs)
            packet = bytearray()
            is_first = True
        else:
            is_first = False

        if n % 1000 == 0:
            print(n)
        n += 1
