import functools
from typing import Generator, Iterator
import logging

import cocotb
from cocotb.triggers import FallingEdge, RisingEdge, Timer
from cocotb.clock import Clock
from decimal import Decimal

from cocotbext.axi import AxiStreamBus, AddressSpace, MemoryRegion
from cocotbext.pcie.core.caps import MsiCapability
from cocotbext.pcie.core.caps.common import PciCapId, PciCap
from cocotbext.pcie.core import RootComplex
from cocotbext.pcie.core.pci import PciDevice
from cocotbext.pcie.xilinx.us import UltraScalePlusPcieDevice, UltraScalePlusPcieFunction

log = logging.getLogger("test")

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

@cocotb.test()
async def test(dut):
    rc = RootComplex()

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
        user_clk=dut.ip.user_clk,
        user_reset=dut.ip.user_reset,
        user_lnk_up=dut.ip.user_lnk_up,
        sys_clk=dut.ip.sys_clk,
        sys_clk_gt=dut.ip.sys_clk_gt,
        sys_reset=dut.ip.sys_reset,
        phy_rdy_out=dut.ip.phy_rdy_out,

        rq_bus=AxiStreamBus.from_prefix(dut.ip, "s_axis_rq"),
        pcie_rq_seq_num0=dut.ip.pcie_rq_seq_num0,
        pcie_rq_seq_num_vld0=dut.ip.pcie_rq_seq_num_vld0,
        pcie_rq_seq_num1=dut.ip.pcie_rq_seq_num1,
        pcie_rq_seq_num_vld1=dut.ip.pcie_rq_seq_num_vld1,
        pcie_rq_tag0=dut.ip.pcie_rq_tag0,
        pcie_rq_tag1=dut.ip.pcie_rq_tag1,
        pcie_rq_tag_av=dut.ip.pcie_rq_tag_av,
        pcie_rq_tag_vld0=dut.ip.pcie_rq_tag_vld0,
        pcie_rq_tag_vld1=dut.ip.pcie_rq_tag_vld1,

        rc_bus=AxiStreamBus.from_prefix(dut.ip, "m_axis_rc"),

        cq_bus=AxiStreamBus.from_prefix(dut.ip, "m_axis_cq"),
        pcie_cq_np_req=dut.ip.pcie_cq_np_req,
        pcie_cq_np_req_count=dut.ip.pcie_cq_np_req_count,

        cc_bus=AxiStreamBus.from_prefix(dut.ip, "s_axis_cc"),

        pcie_tfc_nph_av=dut.ip.pcie_tfc_nph_av,
        pcie_tfc_npd_av=dut.ip.pcie_tfc_npd_av,
        cfg_phy_link_down=dut.ip.cfg_phy_link_down,
        cfg_phy_link_status=dut.ip.cfg_phy_link_status,
        cfg_negotiated_width=dut.ip.cfg_negotiated_width,
        cfg_current_speed=dut.ip.cfg_current_speed,
        cfg_max_payload=dut.ip.cfg_max_payload,
        cfg_max_read_req=dut.ip.cfg_max_read_req,
        cfg_function_status=dut.ip.cfg_function_status,
        cfg_function_power_state=dut.ip.cfg_function_power_state,
        cfg_vf_status=dut.ip.cfg_vf_status,
        cfg_vf_power_state=dut.ip.cfg_vf_power_state,
        cfg_link_power_state=dut.ip.cfg_link_power_state,
        cfg_mgmt_addr=dut.ip.cfg_mgmt_addr,
        cfg_mgmt_function_number=dut.ip.cfg_mgmt_function_number,
        cfg_mgmt_write=dut.ip.cfg_mgmt_write,
        cfg_mgmt_write_data=dut.ip.cfg_mgmt_write_data,
        cfg_mgmt_byte_enable=dut.ip.cfg_mgmt_byte_enable,
        cfg_mgmt_read=dut.ip.cfg_mgmt_read,
        cfg_mgmt_read_data=dut.ip.cfg_mgmt_read_data,
        cfg_mgmt_read_write_done=dut.ip.cfg_mgmt_read_write_done,
        cfg_mgmt_debug_access=dut.ip.cfg_mgmt_debug_access,
        cfg_err_cor_out=dut.ip.cfg_err_cor_out,
        cfg_err_nonfatal_out=dut.ip.cfg_err_nonfatal_out,
        cfg_err_fatal_out=dut.ip.cfg_err_fatal_out,
        cfg_local_error_valid=dut.ip.cfg_local_error_valid,
        cfg_local_error_out=dut.ip.cfg_local_error_out,
        cfg_ltssm_state=dut.ip.cfg_ltssm_state,
        cfg_rx_pm_state=dut.ip.cfg_rx_pm_state,
        cfg_tx_pm_state=dut.ip.cfg_tx_pm_state,
        cfg_rcb_status=dut.ip.cfg_rcb_status,
        cfg_obff_enable=dut.ip.cfg_obff_enable,
        cfg_pl_status_change=dut.ip.cfg_pl_status_change,
        cfg_tph_requester_enable=dut.ip.cfg_tph_requester_enable,
        cfg_tph_st_mode=dut.ip.cfg_tph_st_mode,
        cfg_vf_tph_requester_enable=dut.ip.cfg_vf_tph_requester_enable,
        cfg_vf_tph_st_mode=dut.ip.cfg_vf_tph_st_mode,
        cfg_msg_received=dut.ip.cfg_msg_received,
        cfg_msg_received_data=dut.ip.cfg_msg_received_data,
        cfg_msg_received_type=dut.ip.cfg_msg_received_type,
        cfg_fc_ph=dut.ip.cfg_fc_ph,
        cfg_fc_pd=dut.ip.cfg_fc_pd,
        cfg_fc_nph=dut.ip.cfg_fc_nph,
        cfg_fc_npd=dut.ip.cfg_fc_npd,
        cfg_fc_cplh=dut.ip.cfg_fc_cplh,
        cfg_fc_cpld=dut.ip.cfg_fc_cpld,
        cfg_fc_sel=dut.ip.cfg_fc_sel,
        cfg_dsn=dut.ip.cfg_dsn,
        cfg_bus_number=dut.ip.cfg_bus_number,
        cfg_power_state_change_ack=dut.ip.cfg_power_state_change_ack,
        cfg_power_state_change_interrupt=dut.ip.cfg_power_state_change_interrupt,
        cfg_err_cor_in=dut.ip.cfg_err_cor_in,
        cfg_err_uncor_in=dut.ip.cfg_err_uncor_in,
        cfg_flr_in_process=dut.ip.cfg_flr_in_process,
        cfg_flr_done=dut.ip.cfg_flr_done,
        cfg_vf_flr_in_process=dut.ip.cfg_vf_flr_in_process,
        cfg_vf_flr_func_num=dut.ip.cfg_vf_flr_func_num,
        cfg_vf_flr_done=dut.ip.cfg_vf_flr_done,
        cfg_link_training_enable=dut.ip.cfg_link_training_enable,
        cfg_interrupt_int=dut.ip.cfg_interrupt_int,
        cfg_interrupt_pending=dut.ip.cfg_interrupt_pending,
        cfg_interrupt_sent=dut.ip.cfg_interrupt_sent,
        cfg_interrupt_msi_sent=dut.ip.cfg_interrupt_msi_sent,
        cfg_interrupt_msi_fail=dut.ip.cfg_interrupt_msi_fail,
        cfg_interrupt_msi_function_number=dut.ip.cfg_interrupt_msi_function_number,
        cfg_interrupt_msix_enable=dut.ip.cfg_interrupt_msix_enable,
        cfg_interrupt_msix_mask=dut.ip.cfg_interrupt_msix_mask,
        cfg_interrupt_msix_vf_enable=dut.ip.cfg_interrupt_msix_vf_enable,
        cfg_interrupt_msix_vf_mask=dut.ip.cfg_interrupt_msix_vf_mask,
        cfg_interrupt_msix_address=dut.ip.cfg_interrupt_msix_address,
        cfg_interrupt_msix_data=dut.ip.cfg_interrupt_msix_data,
        cfg_interrupt_msix_int=dut.ip.cfg_interrupt_msix_int,
        cfg_interrupt_msix_vec_pending=dut.ip.cfg_interrupt_msix_vec_pending,
        cfg_interrupt_msix_vec_pending_status=dut.ip.cfg_interrupt_msix_vec_pending_status,
        cfg_hot_reset_out=dut.ip.cfg_hot_reset_out,
        cfg_config_space_enable=dut.ip.cfg_config_space_enable,
        cfg_req_pm_transition_l23_ready=dut.ip.cfg_req_pm_transition_l23_ready,
        cfg_hot_reset_in=dut.ip.cfg_hot_reset_in,
        cfg_ds_port_number=dut.ip.cfg_ds_port_number,
        cfg_ds_bus_number=dut.ip.cfg_ds_bus_number,
        cfg_ds_device_number=dut.ip.cfg_ds_device_number,
        cfg_ext_read_received=dut.ip.cfg_ext_read_received,
        cfg_ext_write_received=dut.ip.cfg_ext_write_received,
        cfg_ext_register_number=dut.ip.cfg_ext_register_number,
        cfg_ext_function_number=dut.ip.cfg_ext_function_number,
        cfg_ext_write_data=dut.ip.cfg_ext_write_data,
        cfg_ext_write_byte_enable=dut.ip.cfg_ext_write_byte_enable,
        cfg_ext_read_data=dut.ip.cfg_ext_read_data,
        cfg_ext_read_data_valid=dut.ip.cfg_ext_read_data_valid,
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

    await FallingEdge(dut.ip.user_reset)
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
        print(f"Queue {queue} is {queue_size}")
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

    data = MemoryRegion(0x80000000)
    rc.mem_address_space.register_region(data, 0x180000000, 0x80000000)

    async def checkCompletion(mem, pos, len, id, flags):
        desc = await mem.read(pos, 16)
        print(desc.hex())
        return desc[8:12] == len and desc[12:14] == id and desc[14:16] == flags
    zeroLen = b'\00\00\00\00'

    # Fill the receiveq
    await m_desc[0].write(0x00, 0x1beef0000.to_bytes(8, 'little') + (16384).to_bytes(4, 'little') + b'\x00\x00' + b'\x82\x00')#A
    await m_desc[0].write(0x10, 0x1dead0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x11\x11' + b'\x83\x00')#B
    await m_desc[0].write(0x20, 0x1dead1000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\x22\x22' + b'\x82\x00')#B
    await m_desc[0].write(0x30, 0x1deaf0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x33\x33' + b'\x83\x00')#C
    await m_desc[0].write(0x40, 0x1deaf1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x44\x44' + b'\x83\x00')#C
    await m_desc[0].write(0x50, 0x1deaf2000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x55\x55' + b'\x83\x00')#C
    await m_desc[0].write(0x60, 0x1deaf3000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x66\x66' + b'\x83\x00')#C
    await m_desc[0].write(0x70, 0x1deaf4000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x77\x77' + b'\x83\x00')#C
    await m_desc[0].write(0x80, 0x1deaf5000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x88\x88' + b'\x83\x00')#C
    await m_desc[0].write(0x90, 0x1deaf6000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x99\x99' + b'\x83\x00')#C
    await m_desc[0].write(0xa0, 0x1deaf7000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xaa\xaa' + b'\x82\x00')#C
    await m_desc[0].write(0xb0, 0xdecaf0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xbb\xbb' + b'\x83\x00')#D
    await m_desc[0].write(0xc0, 0xdecaf1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xcc\xcc' + b'\x83\x00')#D
    await m_desc[0].write(0xd0, 0xdecaf2000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xdd\xdd' + b'\x83\x00')#D
    await m_desc[0].write(0xe0, 0xdecaf3000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xee\xee' + b'\x83\x00')#D
    await m_desc[0].write(0xf0, 0xdecaf4000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\xff\xff' + b'\x82\x00')#D

    # Fill the transmitq
    await m_desc[1].write(0x00, 0x1cafe0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x00\x00' + b'\x81\x00')#A
    await m_desc[1].write(0x10, 0x1cafe1000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\x11\x11' + b'\x80\x00')#A
    await m_desc[1].write(0x20, 0x1affe0000.to_bytes(8, 'little') +    (16).to_bytes(4, 'little') + b'\x22\x22' + b'\x81\x00')#B
    await m_desc[1].write(0x30, 0x1affe0010.to_bytes(8, 'little') +  (4080).to_bytes(4, 'little') + b'\x33\x33' + b'\x83\x00')#B
    await m_desc[1].write(0x40, 0x1affe1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x44\x44' + b'\x82\x00')#B
    await m_desc[1].write(0x50, 0x1caff0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x55\x55' + b'\x81\x00')#C
    await m_desc[1].write(0x60, 0x1caff1000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\x66\x66' + b'\x80\x00')#C
    await m_desc[1].write(0x70, 0x1caca0000.to_bytes(8, 'little') + (16384).to_bytes(4, 'little') + b'\x77\x77' + b'\x80\x00')#D
    await m_desc[1].write(0x80, 0x1aafe0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x88\x88' + b'\x81\x00')#E
    await m_desc[1].write(0x90, 0x1aafe1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x99\x99' + b'\x81\x00')#E
    await m_desc[1].write(0xa0, 0x1aafe2000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xaa\xaa' + b'\x81\x00')#E
    await m_desc[1].write(0xb0, 0x1aafe3000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xbb\xbb' + b'\x81\x00')#E
    await m_desc[1].write(0xc0, 0x1aafe4000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xcc\xcc' + b'\x81\x00')#E
    await m_desc[1].write(0xd0, 0x1aafe5000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xdd\xdd' + b'\x81\x00')#E
    await m_desc[1].write(0xe0, 0x1aafe6000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xee\xee' + b'\x81\x00')#E
    await m_desc[1].write(0xf0, 0x1aafe7000.to_bytes(8, 'little') +  (1337).to_bytes(4, 'little') + b'\xff\xff' + b'\x80\x00')#E

    # Notify
    await notify.write(0, b'\x00\x00\x00\x00')
    await notify.write(0, b'\x01\x00\x00\x00')
    for _ in range(4000):
        await FallingEdge(dut.clk)

    # Assert that messages were completed
    assert await checkCompletion(m_desc[0], 0x00, (16384).to_bytes(4, 'little'), b'\x00\x00', b'\x82\x80')
    assert await checkCompletion(m_desc[0], 0x10,  (5632).to_bytes(4, 'little'), b'\x11\x11', b'\x82\x80')
    assert await checkCompletion(m_desc[0], 0x30, (32768).to_bytes(4, 'little'), b'\x33\x33', b'\x82\x80')
    assert await checkCompletion(m_desc[0], 0xb0, (17920).to_bytes(4, 'little'), b'\xbb\xbb', b'\x82\x80')

    assert await checkCompletion(m_desc[1], 0x00,     (0).to_bytes(4, 'little'), b'\x00\x00', b'\x80\x80')
    assert await checkCompletion(m_desc[1], 0x20,  (8176).to_bytes(4, 'little'), b'\x22\x22', b'\x82\x80')
    assert await checkCompletion(m_desc[1], 0x50,     (0).to_bytes(4, 'little'), b'\x55\x55', b'\x80\x80')
    assert await checkCompletion(m_desc[1], 0x70,     (0).to_bytes(4, 'little'), b'\x77\x77', b'\x80\x80')
    assert await checkCompletion(m_desc[1], 0x80,     (0).to_bytes(4, 'little'), b'\x88\x88', b'\x80\x80')

    # Notify again, should not do anything (no new messages)
    await notify.write(0, b'\x00\x00\x00\x00')
    await notify.write(0, b'\x01\x00\x00\x00')
    for _ in range(500):
        await FallingEdge(dut.clk)


    # Fill the receiveq
    await m_desc[0].write(0x00, 0x1beef0000.to_bytes(8, 'little') + (16384).to_bytes(4, 'little') + b'\x00\x00' + b'\x02\x80')#A
    await m_desc[0].write(0x10, 0x1dead0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x11\x11' + b'\x03\x80')#B
    await m_desc[0].write(0x20, 0x1dead1000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\x22\x22' + b'\x02\x80')#B
    await m_desc[0].write(0x30, 0x1deaf0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x33\x33' + b'\x03\x80')#C
    await m_desc[0].write(0x40, 0x1deaf1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x44\x44' + b'\x03\x80')#C
    await m_desc[0].write(0x50, 0x1deaf2000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x55\x55' + b'\x03\x80')#C
    await m_desc[0].write(0x60, 0x1deaf3000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x66\x66' + b'\x03\x80')#C
    await m_desc[0].write(0x70, 0x1deaf4000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x77\x77' + b'\x03\x80')#C
    await m_desc[0].write(0x80, 0x1deaf5000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x88\x88' + b'\x03\x80')#C
    await m_desc[0].write(0x90, 0x1deaf6000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x99\x99' + b'\x03\x80')#C
    await m_desc[0].write(0xa0, 0x1deaf7000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xaa\xaa' + b'\x02\x80')#C
    await m_desc[0].write(0xb0, 0xdecaf0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xbb\xbb' + b'\x03\x80')#D
    await m_desc[0].write(0xc0, 0xdecaf1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xcc\xcc' + b'\x03\x80')#D
    await m_desc[0].write(0xd0, 0xdecaf2000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xdd\xdd' + b'\x03\x80')#D
    await m_desc[0].write(0xe0, 0xdecaf3000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xee\xee' + b'\x03\x80')#D
    await m_desc[0].write(0xf0, 0xdecaf4000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\xff\xff' + b'\x02\x80')#D

    # Fill the transmitq
    await m_desc[1].write(0x00, 0x1cafe0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x00\x00' + b'\x01\x80')#A
    await m_desc[1].write(0x10, 0x1cafe1000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\x11\x11' + b'\x00\x80')#A
    await m_desc[1].write(0x20, 0x1affe0000.to_bytes(8, 'little') +    (16).to_bytes(4, 'little') + b'\x22\x22' + b'\x01\x80')#B
    await m_desc[1].write(0x30, 0x1affe0010.to_bytes(8, 'little') +  (4080).to_bytes(4, 'little') + b'\x33\x33' + b'\x03\x80')#B
    await m_desc[1].write(0x40, 0x1affe1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x44\x44' + b'\x02\x80')#B
    await m_desc[1].write(0x50, 0x1caff0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x55\x55' + b'\x01\x80')#C
    await m_desc[1].write(0x60, 0x1caff1000.to_bytes(8, 'little') +  (1536).to_bytes(4, 'little') + b'\x66\x66' + b'\x00\x80')#C
    await m_desc[1].write(0x70, 0x1caca0000.to_bytes(8, 'little') + (16384).to_bytes(4, 'little') + b'\x77\x77' + b'\x00\x80')#D
    await m_desc[1].write(0x80, 0x1aafe0000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x88\x88' + b'\x01\x80')#E
    await m_desc[1].write(0x90, 0x1aafe1000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\x99\x99' + b'\x01\x80')#E
    await m_desc[1].write(0xa0, 0x1aafe2000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xaa\xaa' + b'\x01\x80')#E
    await m_desc[1].write(0xb0, 0x1aafe3000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xbb\xbb' + b'\x01\x80')#E
    await m_desc[1].write(0xc0, 0x1aafe4000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xcc\xcc' + b'\x01\x80')#E
    await m_desc[1].write(0xd0, 0x1aafe5000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xdd\xdd' + b'\x01\x80')#E
    await m_desc[1].write(0xe0, 0x1aafe6000.to_bytes(8, 'little') +  (4096).to_bytes(4, 'little') + b'\xee\xee' + b'\x01\x80')#E
    await m_desc[1].write(0xf0, 0x1aafe7000.to_bytes(8, 'little') +  (1337).to_bytes(4, 'little') + b'\xff\xff' + b'\x00\x80')#E

    # Notify
    await notify.write(0, b'\x00\x00\x00\x00')
    await notify.write(0, b'\x01\x00\x00\x00')
    for _ in range(4000):
        await FallingEdge(dut.clk)

    # Assert that messages were completed
    assert await checkCompletion(m_desc[0], 0x00, (16384).to_bytes(4, 'little'), b'\x00\x00', b'\x02\x00')
    assert await checkCompletion(m_desc[0], 0x10,  (5632).to_bytes(4, 'little'), b'\x11\x11', b'\x02\x00')
    assert await checkCompletion(m_desc[0], 0x30, (32768).to_bytes(4, 'little'), b'\x33\x33', b'\x02\x00')
    assert await checkCompletion(m_desc[0], 0xb0, (17920).to_bytes(4, 'little'), b'\xbb\xbb', b'\x02\x00')

    assert await checkCompletion(m_desc[1], 0x00,     (0).to_bytes(4, 'little'), b'\x00\x00', b'\x00\x00')
    assert await checkCompletion(m_desc[1], 0x20,  (8176).to_bytes(4, 'little'), b'\x22\x22', b'\x02\x00')
    assert await checkCompletion(m_desc[1], 0x50,     (0).to_bytes(4, 'little'), b'\x55\x55', b'\x00\x00')
    assert await checkCompletion(m_desc[1], 0x70,     (0).to_bytes(4, 'little'), b'\x77\x77', b'\x00\x00')
    assert await checkCompletion(m_desc[1], 0x80,     (0).to_bytes(4, 'little'), b'\x88\x88', b'\x00\x00')
