import functools
from typing import Generator, Iterator
import logging

import cocotb
from cocotb.triggers import FallingEdge, RisingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

from cocotbext.axi import AxiStreamBus, AddressSpace, MemoryRegion, Pool
from cocotbext.pcie.core.caps import MsiCapability
from cocotbext.pcie.core.caps.common import PciCapId, PciCap
from cocotbext.pcie.core import RootComplex
from cocotbext.pcie.core.pci import PciDevice
from cocotbext.pcie.xilinx.us import UltraScalePlusPcieDevice, UltraScalePlusPcieFunction

log = logging.getLogger("test")
logging.getLogger("cocotb.ip").setLevel(logging.WARN)

class VendorCap(PciCap):
    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        self.cap_id = PciCapId.VNDR
        self.length = 1

async def get_cap(dev: PciDevice, cfg_type):
    ptr = await dev.config_read_byte(0x34)
    ptr = ptr & 0xfc

    while ptr > 0:
        val = await dev.config_read(ptr, 2)

        cap_id = val[0]
        next_ptr = val[1] & 0xfc

        if cap_id == PciCapId.VNDR:
            type = await dev.config_read_byte(ptr + 3)
            bar = await dev.config_read_byte(ptr + 4)
            if type == cfg_type:
                log.info(f"Found vendor cap with type {type} and BAR {bar} at {ptr:x}")
                return ptr

        ptr = next_ptr

class MappedRegion:
    async def map(self, dev: PciDevice, ptr):
        bar = await dev.config_read_byte(ptr + 4)
        self.offset = await dev.config_read_dword(ptr + 8)
        self.length = await dev.config_read_dword(ptr + 12)
        log.info(f"Mapped vendor cap with BAR {bar} at offset {self.offset:x} and length {self.length:x}")

        self.window: AddressSpace = dev.bar_window[bar]

        return self

    async def read(self, address, length):
        assert address + length <= self.length
        return await self.window.read(address + self.offset, length)

    async def write(self, address, data):
        assert address + len(data) <= self.length
        await self.window.write(address + self.offset, data)

class Message:
    def __init__(self, pool: Pool, readLen: list[int], writeLen: list[int], id: int, wrap: bool, readOfs: int = 0, writeOfs: int = 0) -> None:
        # Remember info for completion check
        self.id = id
        self.wrap = wrap
        self.writeLen = sum(writeLen)

        self.readMem = pool.alloc_region((sum(readLen) + 0xfff) & ~0xfff + readOfs) if readLen else None
        self.writeMem = pool.alloc_region((sum(writeLen) + 0xfff) & ~0xfff + writeOfs) if writeLen else None
        self.descs = []
        readPos = readOfs
        writePos = writeOfs
        for length in readLen:
            self.descs.append(bytearray(self.readMem.get_absolute_address(readPos).to_bytes(8, 'little') + length.to_bytes(4, 'little') + id.to_bytes(2, 'little') + b'\x01\x00'))
            readPos += length
        for length in writeLen:
            self.descs.append(bytearray(self.writeMem.get_absolute_address(writePos).to_bytes(8, 'little') + length.to_bytes(4, 'little') + id.to_bytes(2, 'little') + b'\x03\x00'))
            writePos += length
        
        # Clear NEXT in last descriptor
        self.descs[-1][14] = self.descs[-1][14] & 0xfe
        # Set descriptor as available
        for i in range(len(self.descs)):
            self.descs[i][15 if wrap else 14] |= 0x80

    async def push(self, mem: MemoryRegion, offset: int) -> int:
        # Remember info for completion check
        self.desc_mem = mem
        self.offset = offset

        read = f"{self.readMem.get_absolute_address(0):016x}" if self.readMem else None
        write = f"{self.writeMem.get_absolute_address(0):016x}" if self.writeMem else None
        print(f"Pushing descriptor to {offset:02x}, read buf is at {read}, write buf is at {write}")
        for desc in self.descs:
            await mem.write(offset, desc)
            offset += 0x10
        return offset

    async def checkCompletion(self):
        desc = await self.desc_mem.read(self.offset, 0x10)
        print(desc.hex())
        flags = bytearray(b'\x00\x00' if self.wrap else b'\x80\x80')
        if self.writeMem:
            flags[0] |= 0x2
        assert desc[8:12] == self.writeLen.to_bytes(4, 'little')
        assert desc[12:14] == self.id.to_bytes(2, 'little')
        assert desc[14:16] == flags

@cocotb.test()
async def test(dut):
    rc = RootComplex()

    ip = dut.pcie_1.ip

    usp = UltraScalePlusPcieDevice(
        pcie_generation=3,
        pcie_link_width=4,
        user_clk_frequency=250e6,
        alignment="dword",
        cq_straddle=False,
        cc_straddle=False,
        rq_straddle=False,
        rc_straddle=False,
        rc_4tlp_straddle=False,
        pf_count=1,
        max_payload_size=128,
        enable_client_tag=True,
        enable_extended_tag=False,
        enable_parity=False,
        enable_rx_msg_interface=True,
        enable_sriov=True,
        enable_extended_configuration=True,

        pf0_msi_enable=True,
        pf0_msi_count=1,
        pf1_msi_enable=False,
        pf1_msi_count=1,
        pf2_msi_enable=False,
        pf2_msi_count=1,
        pf3_msi_enable=False,
        pf3_msi_count=1,
        pf0_msix_enable=True,
        pf0_msix_table_size=4,
        pf0_msix_table_bir=1,
        pf0_msix_table_offset=0x00000000,
        pf0_msix_pba_bir=1,
        pf0_msix_pba_offset=0x00000800,
        pf1_msix_enable=False,
        pf1_msix_table_size=0,
        pf1_msix_table_bir=0,
        pf1_msix_table_offset=0x00000000,
        pf1_msix_pba_bir=0,
        pf1_msix_pba_offset=0x00000000,
        pf2_msix_enable=False,
        pf2_msix_table_size=0,
        pf2_msix_table_bir=0,
        pf2_msix_table_offset=0x00000000,
        pf2_msix_pba_bir=0,
        pf2_msix_pba_offset=0x00000000,
        pf3_msix_enable=False,
        pf3_msix_table_size=0,
        pf3_msix_table_bir=0,
        pf3_msix_table_offset=0x00000000,
        pf3_msix_pba_bir=0,
        pf3_msix_pba_offset=0x00000000,

        # signals
        user_clk=ip.user_clk,
        user_reset=ip.user_reset,
        user_lnk_up=ip.user_lnk_up,
        sys_clk=ip.sys_clk,
        sys_clk_gt=ip.sys_clk_gt,
        sys_reset=ip.sys_reset,
        phy_rdy_out=ip.phy_rdy_out,

        rq_bus=AxiStreamBus.from_prefix(ip, "s_axis_rq"),
        pcie_rq_seq_num0=ip.pcie_rq_seq_num0,
        pcie_rq_seq_num_vld0=ip.pcie_rq_seq_num_vld0,
        pcie_rq_seq_num1=ip.pcie_rq_seq_num1,
        pcie_rq_seq_num_vld1=ip.pcie_rq_seq_num_vld1,
        pcie_rq_tag0=ip.pcie_rq_tag0,
        pcie_rq_tag1=ip.pcie_rq_tag1,
        pcie_rq_tag_av=ip.pcie_rq_tag_av,
        pcie_rq_tag_vld0=ip.pcie_rq_tag_vld0,
        pcie_rq_tag_vld1=ip.pcie_rq_tag_vld1,

        rc_bus=AxiStreamBus.from_prefix(ip, "m_axis_rc"),

        cq_bus=AxiStreamBus.from_prefix(ip, "m_axis_cq"),
        pcie_cq_np_req=ip.pcie_cq_np_req,
        pcie_cq_np_req_count=ip.pcie_cq_np_req_count,

        cc_bus=AxiStreamBus.from_prefix(ip, "s_axis_cc"),

        pcie_tfc_nph_av=ip.pcie_tfc_nph_av,
        pcie_tfc_npd_av=ip.pcie_tfc_npd_av,
        cfg_phy_link_down=ip.cfg_phy_link_down,
        cfg_phy_link_status=ip.cfg_phy_link_status,
        cfg_negotiated_width=ip.cfg_negotiated_width,
        cfg_current_speed=ip.cfg_current_speed,
        cfg_max_payload=ip.cfg_max_payload,
        cfg_max_read_req=ip.cfg_max_read_req,
        cfg_function_status=ip.cfg_function_status,
        cfg_function_power_state=ip.cfg_function_power_state,
        cfg_vf_status=ip.cfg_vf_status,
        cfg_vf_power_state=ip.cfg_vf_power_state,
        cfg_link_power_state=ip.cfg_link_power_state,
        cfg_mgmt_addr=ip.cfg_mgmt_addr,
        cfg_mgmt_function_number=ip.cfg_mgmt_function_number,
        cfg_mgmt_write=ip.cfg_mgmt_write,
        cfg_mgmt_write_data=ip.cfg_mgmt_write_data,
        cfg_mgmt_byte_enable=ip.cfg_mgmt_byte_enable,
        cfg_mgmt_read=ip.cfg_mgmt_read,
        cfg_mgmt_read_data=ip.cfg_mgmt_read_data,
        cfg_mgmt_read_write_done=ip.cfg_mgmt_read_write_done,
        cfg_mgmt_debug_access=ip.cfg_mgmt_debug_access,
        cfg_err_cor_out=ip.cfg_err_cor_out,
        cfg_err_nonfatal_out=ip.cfg_err_nonfatal_out,
        cfg_err_fatal_out=ip.cfg_err_fatal_out,
        cfg_local_error_valid=ip.cfg_local_error_valid,
        cfg_local_error_out=ip.cfg_local_error_out,
        cfg_ltssm_state=ip.cfg_ltssm_state,
        cfg_rx_pm_state=ip.cfg_rx_pm_state,
        cfg_tx_pm_state=ip.cfg_tx_pm_state,
        cfg_rcb_status=ip.cfg_rcb_status,
        cfg_obff_enable=ip.cfg_obff_enable,
        cfg_pl_status_change=ip.cfg_pl_status_change,
        cfg_tph_requester_enable=ip.cfg_tph_requester_enable,
        cfg_tph_st_mode=ip.cfg_tph_st_mode,
        cfg_vf_tph_requester_enable=ip.cfg_vf_tph_requester_enable,
        cfg_vf_tph_st_mode=ip.cfg_vf_tph_st_mode,
        cfg_msg_received=ip.cfg_msg_received,
        cfg_msg_received_data=ip.cfg_msg_received_data,
        cfg_msg_received_type=ip.cfg_msg_received_type,
        cfg_fc_ph=ip.cfg_fc_ph,
        cfg_fc_pd=ip.cfg_fc_pd,
        cfg_fc_nph=ip.cfg_fc_nph,
        cfg_fc_npd=ip.cfg_fc_npd,
        cfg_fc_cplh=ip.cfg_fc_cplh,
        cfg_fc_cpld=ip.cfg_fc_cpld,
        cfg_fc_sel=ip.cfg_fc_sel,
        cfg_dsn=ip.cfg_dsn,
        cfg_bus_number=ip.cfg_bus_number,
        cfg_power_state_change_ack=ip.cfg_power_state_change_ack,
        cfg_power_state_change_interrupt=ip.cfg_power_state_change_interrupt,
        cfg_err_cor_in=ip.cfg_err_cor_in,
        cfg_err_uncor_in=ip.cfg_err_uncor_in,
        cfg_flr_in_process=ip.cfg_flr_in_process,
        cfg_flr_done=ip.cfg_flr_done,
        cfg_vf_flr_in_process=ip.cfg_vf_flr_in_process,
        cfg_vf_flr_func_num=ip.cfg_vf_flr_func_num,
        cfg_vf_flr_done=ip.cfg_vf_flr_done,
        cfg_link_training_enable=ip.cfg_link_training_enable,
        cfg_interrupt_int=ip.cfg_interrupt_int,
        cfg_interrupt_pending=ip.cfg_interrupt_pending,
        cfg_interrupt_sent=ip.cfg_interrupt_sent,
        cfg_interrupt_msi_sent=ip.cfg_interrupt_msi_sent,
        cfg_interrupt_msi_fail=ip.cfg_interrupt_msi_fail,
        cfg_interrupt_msi_function_number=ip.cfg_interrupt_msi_function_number,
        cfg_interrupt_msix_enable=ip.cfg_interrupt_msix_enable,
        cfg_interrupt_msix_mask=ip.cfg_interrupt_msix_mask,
        cfg_interrupt_msix_vf_enable=ip.cfg_interrupt_msix_vf_enable,
        cfg_interrupt_msix_vf_mask=ip.cfg_interrupt_msix_vf_mask,
        cfg_interrupt_msix_address=ip.cfg_interrupt_msix_address,
        cfg_interrupt_msix_data=ip.cfg_interrupt_msix_data,
        cfg_interrupt_msix_int=ip.cfg_interrupt_msix_int,
        cfg_interrupt_msix_vec_pending=ip.cfg_interrupt_msix_vec_pending,
        cfg_interrupt_msix_vec_pending_status=ip.cfg_interrupt_msix_vec_pending_status,
        cfg_hot_reset_out=ip.cfg_hot_reset_out,
        cfg_config_space_enable=ip.cfg_config_space_enable,
        cfg_req_pm_transition_l23_ready=ip.cfg_req_pm_transition_l23_ready,
        cfg_hot_reset_in=ip.cfg_hot_reset_in,
        cfg_ds_port_number=ip.cfg_ds_port_number,
        cfg_ds_bus_number=ip.cfg_ds_bus_number,
        cfg_ds_device_number=ip.cfg_ds_device_number,
        cfg_ext_read_received=ip.cfg_ext_read_received,
        cfg_ext_write_received=ip.cfg_ext_write_received,
        cfg_ext_register_number=ip.cfg_ext_register_number,
        cfg_ext_function_number=ip.cfg_ext_function_number,
        cfg_ext_write_data=ip.cfg_ext_write_data,
        cfg_ext_write_byte_enable=ip.cfg_ext_write_byte_enable,
        cfg_ext_read_data=ip.cfg_ext_read_data,
        cfg_ext_read_data_valid=ip.cfg_ext_read_data_valid,
    )
    rc.make_port().connect(usp)

    func: UltraScalePlusPcieFunction = usp.functions[0]
    read_config_register_orig = UltraScalePlusPcieFunction.read_config_register
    async def read_config_register(self, reg):
        await RisingEdge(usp.user_clk)
        usp.cfg_ext_read_received.value = True
        usp.cfg_ext_register_number.value = reg
        usp.cfg_ext_function_number.value = self.function_num
        await RisingEdge(usp.user_clk)
        usp.cfg_ext_read_received.value = False
        if reg >= 0x2C and reg < 0x30:
            for _ in range(0x40000):
                if int(usp.cfg_ext_read_data_valid.value):
                    return usp.cfg_ext_read_data.value
                await RisingEdge(usp.user_clk)
            assert False, "No reply to extended config space read"
        else:
            return await read_config_register_orig(self, reg)
    UltraScalePlusPcieFunction.read_config_register = read_config_register

    # ALSO NEEDED TO PATCH _write_register TO SET PENDING BITS
    func.capabilities.find_by_id(PciCapId.MSI).msi_per_vector_mask_capable = 1


    func.configure_bar(1, 8192)
    func.configure_bar(2, 16384, True, True)

    func.register_capability(VendorCap(), offset=0x2C)

    Clock(dut.clk, 10, 'ns').start()
    Clock(dut.io_slot_clk_p, 10, 'ns').start()

    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    dut.io_slot_rst_n.value = 0
    await Timer(1, 'us')
    await FallingEdge(dut.clk)
    dut.reset.value = 0
    dut.io_slot_rst_n.value = 1

    await FallingEdge(ip.user_reset)
    await Timer(100, 'ns')

    await rc.enumerate()

    dev = rc.find_device(usp.functions[0].pcie_id)
    assert dev
    await dev.enable_device()
    await dev.set_master()

    common_ptr = await get_cap(dev, 1)
    isr_ptr = await get_cap(dev, 3)
    notify_ptr = await get_cap(dev, 2)
    device_ptr = await get_cap(dev, 4)

    common = await MappedRegion().map(dev, common_ptr)
    isr = await MappedRegion().map(dev, isr_ptr)
    notify = await MappedRegion().map(dev, notify_ptr)
    device = await MappedRegion().map(dev, device_ptr)

    # RESET -> ACKNOWLEDGE -> DRIVER
    await common.write(20, b'\x00')
    await common.write(20, b'\x01')
    await common.write(20, b'\x03')
    assert (await common.read(20, 1)) == b'\x03'

    # Read device feature bits (slot 0 and 1)
    await common.write(0, b'\x00\x00\x00\x00')
    feat0 = await common.read(4, 4)
    await common.write(0, b'\x01\x00\x00\x00')
    feat1 = await common.read(4, 4)

    # Write driver feature bits (slot 0 and 1)
    await common.write(8, b'\x00\x00\x00\x00')
    await common.write(12, feat0)
    await common.write(8, b'\x01\x00\x00\x00')
    await common.write(12, feat1)

    # FEATURES_OK, and check if accepted
    await common.write(20, b'\x0b')
    assert (await common.read(20, 1)) == b'\x0b'

    # Common MSI-X
    await common.write(16, b'\x00\x00')
    assert (await common.read(16, 2)) == b'\x00\x00'

    num_queues = int.from_bytes(await common.read(18, 2), 'little')
    m_desc: list[MemoryRegion] = []
    m_driver: list[MemoryRegion] = []
    m_device: list[MemoryRegion] = []
    for queue in range(num_queues):
        # queue_select
        await common.write(22, queue.to_bytes(2, 'little'))

        queue_size = int.from_bytes(await common.read(24, 2), 'little')
        assert queue_size > 0
        queue_size = min(queue_size, 16)
        await common.write(24, queue_size.to_bytes(2, 'little'))

        # queue_msix_vector
        await common.write(26, (queue + 1).to_bytes(2, 'little'))
        assert (await common.read(26, 2)) == (queue + 1).to_bytes(2, 'little')

        desc = rc.mem_pool.alloc_region(queue_size * 16)
        driver = rc.mem_pool.alloc_region(4)
        device = rc.mem_pool.alloc_region(4)

        m_desc.append(desc)
        m_driver.append(driver)
        m_device.append(device)

        print(f"Queue {queue} max size is {queue_size}, desc address is {desc.get_absolute_address(0):016x}")

        await common.write(32, (desc.get_absolute_address(0) & 0xffffffff).to_bytes(4, 'little'))
        await common.write(36, (desc.get_absolute_address(0) >> 32).to_bytes(4, 'little'))
        await common.write(40, (driver.get_absolute_address(0) & 0xffffffff).to_bytes(4, 'little'))
        await common.write(44, (driver.get_absolute_address(0) >> 32).to_bytes(4, 'little'))
        await common.write(48, (device.get_absolute_address(0) & 0xffffffff).to_bytes(4, 'little'))
        await common.write(52, (device.get_absolute_address(0) >> 32).to_bytes(4, 'little'))

        # queue_enable
        await common.write(28, b'\x01\x00')
        assert (await common.read(28, 2)) == b'\x01\x00'

    # DRIVER_OK, and check if accepted
    await common.write(20, b'\x0f')
    assert (await common.read(20, 1)) == b'\x0f'

    print("Init done!")

    iovecs = rc.mem_address_space.create_pool(0x180000000, 0x800000)

    async def checkCompletion(mem, pos, len, id, flags):
        desc = await mem.read(pos, 16)
        print(desc.hex())
        assert desc[8:12] == len
        assert desc[12:14] == id
        assert desc[14:16] == flags

    # TODO: Unaligned buffers

    # Fill the receiveq
    rxMsgA = Message(iovecs, [], [16384], 0x0000, False)
    rxMsgB = Message(iovecs, [], [4096, 1536], 0x1111, False)
    rxMsgC = Message(iovecs, [], [4096]*8, 0x3333, False)
    rxMsgD = Message(iovecs, [], [4096, 4096, 4096, 4096, 1536], 0xbbbb, False)
    offset = 0
    offset = await rxMsgA.push(m_desc[0], offset)
    offset = await rxMsgB.push(m_desc[0], offset)
    offset = await rxMsgC.push(m_desc[0], offset)
    offset = await rxMsgD.push(m_desc[0], offset)
    assert offset == 0x100

    # Fill the transmitq
    txMsgA = Message(iovecs, [4096, 1536], [], 0x0000, False)
    txMsgB = Message(iovecs, [16], [8, 4072, 4096], 0x2222, False, 3, 2)
    txMsgC = Message(iovecs, [4096, 1536], [], 0x5555, False)
    txMsgD = Message(iovecs, [16384], [], 0x7777, False)
    txMsgE = Message(iovecs, [4096]*6+[1337], [], 0x8888, False)
    offset = 0
    offset = await txMsgA.push(m_desc[1], offset)
    offset = await txMsgB.push(m_desc[1], offset)
    offset = await txMsgC.push(m_desc[1], offset)
    offset = await txMsgD.push(m_desc[1], offset)
    offset = await txMsgE.push(m_desc[1], offset)
    assert offset == 0x100

    await txMsgB.readMem.write(0, b'###Hello World! >:D')

    # Notify
    await notify.write(0, b'\x00\x00\x00\x00')
    await notify.write(0, b'\x01\x00\x00\x00')
    for _ in range(8000):
        await FallingEdge(dut.clk)

    # Assert that messages were completed
    await rxMsgA.checkCompletion()
    await rxMsgB.checkCompletion()
    await rxMsgC.checkCompletion()
    await rxMsgD.checkCompletion()

    await txMsgA.checkCompletion()
    await txMsgB.checkCompletion()
    await txMsgC.checkCompletion()
    await txMsgD.checkCompletion()
    await txMsgE.checkCompletion()

    print(txMsgB.writeMem.hexdump(0, 32))

    # Notify again, should not do anything (no new messages)
    await notify.write(0, b'\x00\x00\x00\x00')
    await notify.write(0, b'\x01\x00\x00\x00')
    for _ in range(500):
        await FallingEdge(dut.clk)


    # Fill the receiveq
    rxMsgA = Message(iovecs, [], [16384], 0x0000, True)
    rxMsgB = Message(iovecs, [], [4096, 1536], 0x1111, True)
    rxMsgC = Message(iovecs, [], [4096]*8, 0x3333, True)
    rxMsgD = Message(iovecs, [], [4096, 4096, 4096, 4096, 1536], 0xbbbb, True)
    offset = 0
    offset = await rxMsgA.push(m_desc[0], offset)
    offset = await rxMsgB.push(m_desc[0], offset)
    offset = await rxMsgC.push(m_desc[0], offset)
    offset = await rxMsgD.push(m_desc[0], offset)
    assert offset == 0x100

    # Fill the transmitq
    txMsgA = Message(iovecs, [4096, 1536], [], 0x0000, True)
    txMsgB = Message(iovecs, [16], [4080, 4096], 0x2222, True)
    txMsgC = Message(iovecs, [4096, 1536], [], 0x5555, True)
    txMsgD = Message(iovecs, [16384], [], 0x7777, True)
    txMsgE = Message(iovecs, [4096]*7+[1337], [], 0x8888, True)
    offset = 0
    offset = await txMsgA.push(m_desc[1], offset)
    offset = await txMsgB.push(m_desc[1], offset)
    offset = await txMsgC.push(m_desc[1], offset)
    offset = await txMsgD.push(m_desc[1], offset)
    offset = await txMsgE.push(m_desc[1], offset)
    assert offset == 0x100

    # Notify
    await notify.write(0, b'\x00\x00\x00\x00')
    await notify.write(0, b'\x01\x00\x00\x00')
    for _ in range(8000):
        await FallingEdge(dut.clk)

    # Assert that messages were completed
    await rxMsgA.checkCompletion()
    await rxMsgB.checkCompletion()
    await rxMsgC.checkCompletion()
    await rxMsgD.checkCompletion()

    await txMsgA.checkCompletion()
    await txMsgB.checkCompletion()
    await txMsgC.checkCompletion()
    await txMsgD.checkCompletion()
    await txMsgE.checkCompletion()
