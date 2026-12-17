import logging
import random

import cocotb
import cocotb.types
from cocotb.triggers import FallingEdge, RisingEdge, Timer, Lock, Event
from cocotb.clock import Clock
from cocotb.queue import Queue
from fractions import Fraction

from cocotbext.wishbone.driver import Wishbone, WishboneMaster, WBOp

from cocotbext.axi import AxiStreamBus, AddressSpace, MemoryRegion, Pool, AxiLiteBus, AxiLiteSlave
from cocotbext.pcie.core.caps.common import PciCapId, PciCap
from cocotbext.pcie.core import RootComplex
from cocotbext.pcie.core.tlp import Tlp
from cocotbext.pcie.core.utils import PcieId
from cocotbext.pcie.core.msi import MsiVector
from cocotbext.pcie.core.pci import PciDevice
from cocotbext.pcie.xilinx.us import UltraScalePlusPcieDevice, UltraScalePlusPcieFunction

log = logging.getLogger("test")
logging.getLogger("cocotb.ip").setLevel(logging.WARN)
logging.getLogger("cocotb.pcie.RootComplex").setLevel(logging.WARN)
logging.getLogger("cocotb.pcie.RootPort").setLevel(logging.WARN)
logging.getLogger("cocotb.pcie.UltraScalePlusPcieDevice").setLevel(logging.WARN)
logging.getLogger("cocotb.pcie.UltraScalePlusPcieFunction").setLevel(logging.WARN)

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

class VendorCap(PciCap):
    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        self.cap_id = PciCapId.VNDR
        self.length = 1

async def get_cap(dev: PciDevice, cfg_type, log: logging.Logger):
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
    async def map(self, dev: PciDevice, ptr, log: logging.Logger):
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

    async def read1(self, address):
        return int.from_bytes(await self.read(address, 1), 'little')

    async def read2(self, address):
        return int.from_bytes(await self.read(address, 2), 'little')

    async def read4(self, address):
        return int.from_bytes(await self.read(address, 4), 'little')

    async def write1(self, address, data: int):
        await self.write(address, data.to_bytes(1, 'little'))

    async def write2(self, address, data: int):
        await self.write(address, data.to_bytes(2, 'little'))

    async def write4(self, address, data: int):
        await self.write(address, data.to_bytes(4, 'little'))

    async def write8(self, address, data: int):
        byte = data.to_bytes(8, 'little')
        await self.write(address, byte[0:4])
        await self.write(address + 4, byte[4:8])

# from cocotbext-pcie rc.py, patched with random delay
async def handle_mem_read_tlp(self, tlp):
    self.log.info("Memory read, address 0x%08x, length %d, BE 0x%x/0x%x, tag %d",
            tlp.address, tlp.length, tlp.first_be, tlp.last_be, tlp.tag)

    if not self.mem_address_space.find_regions(tlp.address, tlp.length*4):
        self.log.warning("Memory request did not match any regions: %r", tlp)

        # Unsupported request
        cpl = Tlp.create_ur_completion_for_tlp(tlp, PcieId(0, 0, 0))
        self.log.debug("UR Completion: %r", cpl)
        await self.send(cpl)
        return

    cocotb.start_soon(do_mem_read_tlp(self, tlp))
async def do_mem_read_tlp(self, tlp):
    # perform operation
    addr = tlp.address

    # check for 4k boundary crossing
    if tlp.length*4 > 0x1000 - (addr & 0xfff):
        self.log.warning("Request crossed 4k boundary, discarding request")
        return

    await Timer(random.randint(1, 100), 'ns')

    # perform read
    try:
        data = await self.mem_address_space.read(addr, tlp.length*4)
    except Exception:
        self.log.warning("Memory read operation failed: %r", tlp, exc_info=True)

        # Completer abort
        cpl = Tlp.create_ca_completion_for_tlp(tlp, PcieId(0, 0, 0))
        self.log.debug("CA Completion: %r", cpl)
        await self.send(cpl)
        return

    # prepare completion TLP(s)
    m = 0
    n = 0
    addr = tlp.address+tlp.get_first_be_offset()
    dw_length = tlp.length
    byte_length = tlp.get_be_byte_count()
    max_payload_dw = 32 << self.max_payload_size
    rcb = 64
    if self.read_completion_boundary:
        rcb = 128
    rcb_mask = (rcb-1) & 0xfc

    while m < dw_length:
        cpl = Tlp.create_completion_data_for_tlp(tlp, PcieId(0, 0, 0))

        cpl_dw_length = dw_length - m
        cpl.byte_count = byte_length - n
        if self.split_on_all_rcb:
            # split on every RCB
            cpl_dw_length = min(cpl_dw_length, (rcb - (addr & rcb_mask)) >> 2);
        else:
            # produce largest possible TLPs
            if cpl_dw_length > max_payload_dw:
                cpl_dw_length = max_payload_dw - ((addr & rcb_mask) >> 2)

        cpl.lower_address = addr & 0x7f

        cpl.set_data(data[m*4:(m+cpl_dw_length)*4])

        self.log.debug("Completion: %r", cpl)
        await self.send(cpl)
        await Timer(random.randint(1, 20), 'ns')

        m += cpl_dw_length
        n += cpl_dw_length*4 - (addr & 3)
        addr += cpl_dw_length*4 - (addr & 3)

async def setupPCIe(dut):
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
        pf_count=4,
        max_payload_size=128,
        enable_client_tag=True,
        enable_extended_tag=False,
        enable_parity=False,
        enable_rx_msg_interface=True,
        enable_sriov=True,
        enable_extended_configuration=True,

        pf0_msi_enable=True,
        pf0_msi_count=1,
        pf1_msi_enable=True,
        pf1_msi_count=1,
        pf2_msi_enable=True,
        pf2_msi_count=1,
        pf3_msi_enable=True,
        pf3_msi_count=1,
        pf0_msix_enable=True,
        pf0_msix_table_size=4,
        pf0_msix_table_bir=1,
        pf0_msix_table_offset=0x00000000,
        pf0_msix_pba_bir=1,
        pf0_msix_pba_offset=0x00001000,
        pf1_msix_enable=True,
        pf1_msix_table_size=4,
        pf1_msix_table_bir=1,
        pf1_msix_table_offset=0x00000000,
        pf1_msix_pba_bir=1,
        pf1_msix_pba_offset=0x00001000,
        pf2_msix_enable=True,
        pf2_msix_table_size=4,
        pf2_msix_table_bir=1,
        pf2_msix_table_offset=0x00000000,
        pf2_msix_pba_bir=1,
        pf2_msix_pba_offset=0x00001000,
        pf3_msix_enable=True,
        pf3_msix_table_size=4,
        pf3_msix_table_bir=1,
        pf3_msix_table_offset=0x00000000,
        pf3_msix_pba_bir=1,
        pf3_msix_pba_offset=0x00001000,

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

    RootComplex.handle_mem_read_tlp = handle_mem_read_tlp
    rc = RootComplex()
    rc.make_port().connect(usp)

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

    for i in range(4):
        func: UltraScalePlusPcieFunction = usp.functions[i]
        # ALSO NEEDED TO PATCH _write_register TO SET PENDING BITS
        func.capabilities.find_by_id(PciCapId.MSI).msi_per_vector_mask_capable = 1

        func.configure_bar(1, 8192)
        func.configure_bar(2, 16384, True, True)

        func.register_capability(VendorCap(), offset=0x2C)

    # Reset
    await FallingEdge(dut.clk)
    dut.io_pcie_reset_n.value = 0
    await Timer(1, 'us')
    await FallingEdge(dut.clk)
    dut.io_pcie_reset_n.value = 1

    await FallingEdge(ip.user_reset)
    await Timer(100, 'ns')

    return (rc, usp)

async def enumPCIe(rc, usp):
    await rc.enumerate()

    devs = []
    for i in range(4):
        dev = rc.find_device(usp.functions[i].pcie_id)
        assert dev
        await dev.enable_device()
        await dev.set_master()

        assert await dev.alloc_irq_vectors(4, 4) == 4
        devs.append(dev)

    return (devs, rc.mem_pool, [dev.msi_vectors for dev in devs])

class VirtioDevice:
    def __init__(self, dev: PciDevice, vecs: list[MsiVector], log: logging.Logger) -> None:
        self.dev = dev
        self.vecs = vecs
        self.log = log
        self.notify_lock = Lock()

    async def initialize(self, mem_pool: Pool, queue_names: list[str]):
        common_ptr = await get_cap(self.dev, 1, self.log)
        isr_ptr = await get_cap(self.dev, 3, self.log)
        notify_ptr = await get_cap(self.dev, 2, self.log)
        device_ptr = await get_cap(self.dev, 4, self.log)

        common = await MappedRegion().map(self.dev, common_ptr, self.log)
        isr = await MappedRegion().map(self.dev, isr_ptr, self.log)
        notify = await MappedRegion().map(self.dev, notify_ptr, self.log)
        device = await MappedRegion().map(self.dev, device_ptr, self.log)

        # RESET -> ACKNOWLEDGE -> DRIVER
        await common.write1(20, 0x00)
        for _ in range(1000):
            if await common.read1(20) == 0x00:
                break
            await Timer(100, 'ns')
        else:
            assert False
        await common.write1(20, 0x01)
        await common.write1(20, 0x03)
        assert (await common.read1(20)) == 0x03
        self.log.info("Handshake done")

        # Read device feature bits (slot 0 and 1)
        await common.write4(0, 0)
        feat0 = await common.read4(4)
        await common.write4(0, 1)
        feat1 = await common.read4(4)

        # Write driver feature bits (slot 0 and 1)
        await common.write4(8, 0)
        await common.write4(12, feat0)
        await common.write4(8, 1)
        await common.write4(12, feat1)

        # FEATURES_OK, and check if accepted
        await common.write1(20, 0x0b)
        assert (await common.read1(20)) == 0x0b
        self.log.info("Feature negotiation done")

        # Common MSI-X
        await common.write2(16, 0)
        assert (await common.read2(16)) == 0

        num_queues = await common.read2(18)
        self.queues: list[VirtQueue] = []
        for queue in range(num_queues):
            # queue_select
            await common.write2(22, queue)

            queue_size = await common.read2(24)
            assert queue_size > 0
            await common.write2(24, queue_size)
            assert (await common.read2(24) == queue_size)

            # queue_msix_vector
            assert (await common.read2(26)) == 0xffff
            await common.write2(26, queue + 1)
            assert (await common.read2(26)) == queue + 1

            desc = mem_pool.alloc_region(queue_size * 16)
            driver = mem_pool.alloc_region(4)
            device = mem_pool.alloc_region(4)

            desc_addr = desc.get_absolute_address(0)
            driver_addr = driver.get_absolute_address(0)
            device_addr = device.get_absolute_address(0)
            await common.write8(32, desc_addr)
            await common.write8(40, driver_addr)
            await common.write8(48, device_addr)

            # queue_enable
            assert (await common.read2(28)) == 0x00
            await common.write2(28, 0x01)
            assert (await common.read2(28)) == 0x01
            self.log.info(f"Queue {queue} enabled, size {queue_size}, desc address {desc_addr:016x}")

            self.queues.append(VirtQueue(self.log.getChild(queue_names[queue]), queue, queue_size, desc, notify, self.notify_lock, self.vecs[queue + 1]))

        # DRIVER_OK, and check if accepted
        await common.write1(20, 0x0f)
        assert (await common.read1(20)) == 0x0f
        self.log.info("VirtIO initialization done")

async def setupNIC(dut):
    for lane in range(4):
        gty = getattr(dut.nicPort, f"lanes_{lane}_lane").gty

        Clock(gty.rxoutclk_out, Fraction(64, 10), 'ns').start()
        Clock(gty.txoutclk_out, Fraction(64, 10), 'ns').start()

        async def resetLogic(lane, gty):
            while True:
                await RisingEdge(gty.gtwiz_reset_all_in)
                log.info(f"Lane {lane} reset")
                gty.txpmaresetdone_out.value = False
                gty.txprgdivresetdone_out.value = False
                gty.gtwiz_reset_tx_done_out.value = False
                gty.rxpmaresetdone_out.value = False
                gty.rxprgdivresetdone_out.value = False
                gty.gtwiz_reset_rx_done_out.value = False
                await FallingEdge(gty.gtwiz_reset_all_in)

                await Timer(1, 'us')
                gty.txpmaresetdone_out.value = True
                gty.txprgdivresetdone_out.value = True
                await Timer(1, 'us')
                gty.gtwiz_reset_tx_done_out.value = True

                await Timer(1, 'us')
                gty.rxpmaresetdone_out.value = True
                gty.rxprgdivresetdone_out.value = True
                await Timer(1, 'us')
                gty.gtwiz_reset_rx_done_out.value = True
        cocotb.start_soon(resetLogic(lane, gty))

        async def loopback(gty):
            prev_tx = 0
            slip = 20
            while True:
                await FallingEdge(gty.rxoutclk_out)
                if gty.rxgearboxslip_in.value:
                    slip = (slip + 1) % 66
                # MSB first
                tx = (gty.txheader_in.value.to_unsigned() & 0x3) << 64 | (gty.txdata_in.value.to_unsigned() & 0xffffffffffffffff)
                rx = ((prev_tx << 66 | tx) >> slip)
                prev_tx = tx
                gty.rxheader_out.value = (rx >> 64) & 0x3
                gty.rxdata_out.value = rx & 0xffffffffffffffff
        cocotb.start_soon(loopback(gty))

async def waitUntilTrue(sig, clk, max_cycles):
    for _ in range(max_cycles):
        await FallingEdge(clk)
        if isinstance(sig.value, cocotb.types.Logic) and sig.value:
            return True
        if isinstance(sig.value, cocotb.types.LogicArray) and all(x for x in sig.value):
            return True
    return False

async def resetNIC(dut, log: logging.Logger):
    await FallingEdge(dut.clk)
    dut.io_commands_nic_reset_pma.value = 1
    await FallingEdge(dut.clk)
    dut.io_commands_nic_reset_pma.value = 0

    assert await waitUntilTrue(dut.io_status_nic_qpll_lock, dut.clk, 10000)
    log.info("QPLL locked")
    assert await waitUntilTrue(dut.io_status_nic_tx_clock, dut.clk, 10000)
    log.info("TX clock running")
    assert await waitUntilTrue(dut.io_status_nic_tx_running, dut.clk, 10000)
    log.info("TX running")
    assert await waitUntilTrue(dut.io_status_nic_rx_clock, dut.clk, 10000)
    log.info("RX clock running")
    assert await waitUntilTrue(dut.io_status_nic_rx_running, dut.clk, 10000)
    log.info("RX running")
    assert await waitUntilTrue(dut.io_status_nic_block_lock, dut.clk, 10000)
    log.info("Block lock done")
    assert await waitUntilTrue(dut.io_status_nic_marker_lock, dut.clk, 10000)
    log.info("Marker lock done")
    assert await waitUntilTrue(dut.io_status_nic_aligned, dut.clk, 10000)
    log.info("Alignment done")

class Descriptor:
    def __init__(self, data = bytearray([0] * 16)) -> None:
        self.data = bytearray(data)

    @property
    def bytes(self):
        return self.data
    @bytes.setter
    def bytes(self, data):
        assert len(data) == 16
        self.data = bytearray(data)

    @property
    def addr(self):
        return int.from_bytes(self.data[0:8], 'little')
    @addr.setter
    def addr(self, addr):
        self.data[0:8] = addr.to_bytes(8, 'little')

    @property
    def length(self):
        return int.from_bytes(self.data[8:12], 'little')
    @length.setter
    def length(self, length):
        self.data[8:12] = length.to_bytes(4, 'little')

    @property
    def id(self):
        return int.from_bytes(self.data[12:14], 'little')
    @id.setter
    def id(self, id):
        self.data[12:14] = id.to_bytes(2, 'little')

    @property
    def next(self):
        return bool(self.data[14] & 0x1)
    @next.setter
    def next(self, val):
        self.data[14] = (self.data[14] & 0xfe) | (0x1 if val else 0)

    @property
    def write(self):
        return bool(self.data[14] & 0x2)
    @write.setter
    def write(self, val):
        self.data[14] = (self.data[14] & 0xfd) | (0x2 if val else 0)

    @property
    def avail(self):
        return bool(self.data[14] & 0x80)
    @avail.setter
    def avail(self, val):
        self.data[14] = (self.data[14] & 0x7f) | (0x80 if val else 0)

    @property
    def used(self):
        return bool(self.data[15] & 0x80)
    @used.setter
    def used(self, val):
        self.data[15] = (self.data[15] & 0x7f) | (0x80 if val else 0)

    def set_avail(self, device_wrap):
        self.avail = device_wrap
        self.used = not device_wrap

    def check_used(self, driver_wrap):
        return self.avail == driver_wrap and self.used == driver_wrap


class VirtQueue:
    def __init__(self, log: logging.Logger, id: int, size: int, desc_mem: MemoryRegion, notify: MappedRegion, notify_lock: Lock, msix: MsiVector):
        log.setLevel(logging.WARN)

        self.log = log
        self.id = id
        self.size = size
        self.desc_mem = desc_mem
        self.notify = notify
        self.notify_lock = notify_lock
        self.msix = msix

        self.next_avail = 0
        self.next_used = 0
        self.driver_wrap = True
        self.device_wrap = True
        self.free_descriptors = size

        self.pending_notify = False
        self.inflight: dict[int, list[tuple[int, MemoryRegion]]] = {}

        self.msix.cb.append(self.handle_used)

        self.descriptor_freed = Event()
        self.completion_queue: Queue[tuple[list[tuple[int, MemoryRegion]], int, bool]] = Queue(4)

        self.msg_avail = 0
        self.msg_used = 0
        self.bytes_out = 0
        self.bytes_in = 0

    def bump_next_avail(self):
        self.next_avail = self.next_avail + 1
        if self.next_avail == self.size:
            self.next_avail = 0
            self.device_wrap = not self.device_wrap

    def bump_next_used(self, num):
        self.log.debug(f"Bump next_used {self.next_used} by {num}")
        self.next_used = self.next_used + num
        if self.next_used >= self.size:
            self.next_used -= self.size
            self.driver_wrap = not self.driver_wrap

    async def do_notify(self):
        if not self.pending_notify: return
        self.log.debug("Notifying device")
        async with self.notify_lock:
            await self.notify.write(0, self.id.to_bytes(2, 'little'))
            await Timer(10, 'ns')
        self.pending_notify = False

    async def handle_used(self):
        first = True
        while True:
            desc = Descriptor(await self.desc_mem.read(16 * self.next_used, 16))
            if not desc.check_used(self.driver_wrap):
                if first:
                    self.log.warning(f"No used descriptor after interrupt at {self.next_used}")
                return
            first = False

            assert desc.id in self.inflight
            bufs = self.inflight[desc.id]
            self.log.info(f"Completion for ID {desc.id}, len {desc.length}")

            del self.inflight[desc.id]
            self.bump_next_used(len(bufs))
            self.free_descriptors += len(bufs)
            self.descriptor_freed.set()

            self.msg_used += 1
            self.bytes_in += desc.length
            self.bytes_out += sum(buf[1].size for buf in bufs)

            await self.completion_queue.put((bufs, desc.length, desc.write))

    async def make_available(self, iovecs: list[tuple[int, bool, MemoryRegion]]):
            while len(iovecs) > self.free_descriptors:
                self.log.debug("Queue full, waiting...")
                await self.do_notify()
                self.descriptor_freed.clear()
                await self.descriptor_freed.wait()

            id = random.randint(0, 65535)
            while id in self.inflight:
                id = random.randint(0, 65535)

            first = None
            first_pos = None
            for n, (handle, write, buf) in enumerate(iovecs):
                desc = Descriptor()
                desc.addr = buf.get_absolute_address(0)
                desc.length = buf.size
                desc.id = id if n == len(iovecs)-1 else 0xffff
                desc.write = write
                desc.next = (n+1) != len(iovecs)
                desc.set_avail(self.device_wrap)
                if n > 0:
                    await self.desc_mem.write(16 * self.next_avail, desc.bytes)
                else:
                    first = desc
                    first_pos = self.next_avail
                self.bump_next_avail()

            assert first is not None and first_pos is not None

            self.inflight[id] = [(handle, buf) for (handle, write, buf) in iovecs]
            self.free_descriptors -= len(iovecs)
            await self.desc_mem.write(16 * first_pos, first.bytes)

            iovec_str = ', '.join(f'{buf.get_absolute_address(0):08x}+{buf.size:04x}' for (_, _, buf) in iovecs)
            self.log.info(f"Made message available, first pos {first_pos}, id {id}, has {len(iovecs)} iovecs: {iovec_str}")
            self.pending_notify = True

            self.msg_avail += 1

    async def drain(self):
        await self.do_notify()
        while self.inflight:
            self.descriptor_freed.clear()
            await self.descriptor_freed.wait()

async def packetSource(txPort: int, packets: Queue[bytes], log: logging.Logger, gap_us: float):
    packetCounters = [0 for _ in range(3)]
    while True:
        num_packets = int(pow(2, random.random() * 8))
        for _ in range(num_packets):
            rxPort = random.randint(0, 2)
            packetCtr = packetCounters[rxPort]
            packetCounters[rxPort] += 1

            if random.random() < 0.5:
                pkt_length = random.randint(14, 128)
            else:
                pkt_length = random.randint(1280, 9230)
            pkt = bytearray([rxPort, txPort]) + packetCtr.to_bytes(4, 'big') + pkt_length.to_bytes(2, 'big') + bytearray(random.Random(packetCtr).randbytes(pkt_length - 8))

            log.debug(f"TX {txPort} -> {rxPort}: {packetCtr} - {pkt.hex()}")
            await packets.put(bytes(pkt))

            if gap_us:
                await Timer(gap_us, 'us')

async def packetSink(rxPort: int, packets: Queue[bytes], log: logging.Logger, lossless: bool, restarted: bool):
    nextPacketCounter = [0 for _ in range(3)]
    numPackets = 0
    while True:
        pkt = await packets.get()

        assert pkt[0] == rxPort
        txPort = pkt[1]
        packetCtr = int.from_bytes(pkt[2:6], 'big')
        pkt_length = int.from_bytes(pkt[6:8], 'big')

        log.debug(f"RX {txPort} -> {rxPort}: {packetCtr} - {pkt.hex()}")

        # Might have padding bytes on short packets
        assert len(pkt) >= pkt_length
        payload = pkt[8:pkt_length]

        if restarted and numPackets < 32:
            # Old packets can be left in the queue
            pass
        elif lossless:
            assert packetCtr == nextPacketCounter[txPort]
        else:
            assert packetCtr >= nextPacketCounter[txPort]
        nextPacketCounter[txPort] = packetCtr + 1
        numPackets += 1

        expected = random.Random(packetCtr).randbytes(len(payload))
        assert payload == expected

async def driveTx(queue: VirtQueue, pool: Pool, packets: Queue[bytes], pageSize: int):
    page_region = pool.alloc_region(16384 * pageSize)
    avail_pages = list(range(pageSize))
    def get_page():
        (id,) = random.sample(avail_pages, 1)
        avail_pages.remove(id)
        page = page_region.create_window(pageSize * id, pageSize)
        return (id, page)

    async def pop():
        while True:
            (iovecs, length, write) = await queue.completion_queue.get()
            assert not write and length == 0
            # Free iovec pages
            for (id, _) in iovecs:
                avail_pages.append(id)
    cocotb.start_soon(pop())

    while True:
        pkt = await packets.get()
        iovecs = []

        (id, buf) = get_page()
        offset = random.randint(0, 63) # Offset within page
        buf = buf.create_window(offset, 12)
        await buf.write(0, b'\x00') # TODO
        iovecs.append((id, False, buf))

        while pkt:
            (id, buf) = get_page()
            offset = random.randint(0, 63) # Offset within page
            length = min(len(pkt), pageSize - offset)
            buf = buf.create_window(offset, length)
            await buf.write(0, pkt[0:length])
            iovecs.append((id, False, buf))
            pkt = pkt[length:]

        await queue.make_available(iovecs)
        await queue.do_notify()

async def driveRx(queue: VirtQueue, pool: Pool, packets: Queue[bytes], pageSize: int):
    page_region = pool.alloc_region(16384 * pageSize)
    avail_pages = list(range(16384))
    def get_page():
        (id,) = random.sample(avail_pages, 1)
        avail_pages.remove(id)
        page = page_region.create_window(pageSize * id, pageSize)
        return (id, page)

    async def pop():
        while True:
            (iovecs, length, write) = await queue.completion_queue.get()
            assert write
            assert length >= 12

            data = bytearray()
            for id, buf in iovecs:
                bufLen = min(length, buf.size)
                data += await buf.read(0, bufLen)
                length -= bufLen

                # Free iovec page
                avail_pages.append(id)

                if length == 0: break

            await packets.put(bytes(data[12:]))
    cocotb.start_soon(pop())

    while True:
        iovecs = []

        (id, buf) = get_page()
        offset = random.randint(0, 63) # Offset within page
        buf = buf.create_window(offset, 12)
        iovecs.append((id, True, buf))

        num_data_pages = (9242 + pageSize - 1) // pageSize
        data_pages = [get_page() for _ in range(num_data_pages)]
        iovecs += [(id, True, buf) for (id, buf) in data_pages]

        await queue.make_available(iovecs)

class VirtioNet(VirtioDevice):
    def __init__(self, dev: PciDevice, vecs: list[MsiVector], port: int):
        super().__init__(dev, vecs, logging.getLogger(f"virtio-net-{port}"))
        self.log.setLevel(logging.INFO)
        self.port = port

    async def run(self, pool: Pool, restarted: bool):
        await self.initialize(pool, ['rx', 'tx'])

        self.tx_packets = Queue(4)
        self.rx_packets = Queue(4)
        self.source = cocotb.start_soon(packetSource(self.port, self.tx_packets, self.log.getChild("source"), 0))
        self.sink = cocotb.start_soon(packetSink(self.port, self.rx_packets, self.log.getChild("sink"), False, restarted))

        self.rx = cocotb.start_soon(driveRx(self.queues[0], pool, self.rx_packets, 4096))
        self.tx = cocotb.start_soon(driveTx(self.queues[1], pool, self.tx_packets, 4096))

    def stop(self):
        self.source.cancel()
        self.sink.cancel()
        self.rx.cancel()
        self.tx.cancel()
        for q in self.queues:
            q.msix.cb.clear()

    def report(self, secs: float):
        rx = self.queues[0]
        tx = self.queues[1]
        msg_tx = f"{tx.msg_avail}/{tx.msg_used} ({tx.bytes_out} B, {tx.bytes_out / (1024 * 1024 * secs)} MiB/s)"
        msg_rx = f"{rx.msg_avail}/{rx.msg_used} ({rx.bytes_in} B, {rx.bytes_in / (1024 * 1024 * secs)} MiB/s)"
        self.log.info(f"TX {msg_tx}, RX {msg_rx}")

    def getInOut(self):
        return (self.queues[0].bytes_in, self.queues[1].bytes_out)

class VirtioBlk(VirtioDevice):
    def __init__(self, dev: PciDevice, vecs: list[MsiVector]):
        super().__init__(dev, vecs, logging.getLogger(f"virtio-blk"))
        self.log.setLevel(logging.INFO)

    async def run(self, pool: Pool):
        await self.initialize(pool, ['blk'])

        async def pop():
            rand = random.Random(1234)
            while True:
                (iovecs, length, write) = await self.queues[0].completion_queue.get()
                assert write
                dataLen = iovecs[1][1].size
                assert length == dataLen + 1
                assert len(iovecs) == 3
                data = await iovecs[1][1].read(0, dataLen)
                status = await iovecs[2][1].read_word(0, ws=1)
                assert status == 0
                expected = rand.randbytes(dataLen)
                assert data == expected
                self.log.info("Blk msg complete")
        cocotb.start_soon(pop())

        while True:
            header = pool.alloc_region(16)
            sectors = random.randint(1, 16)
            dataLen = sectors * 512
            data = pool.alloc_region(dataLen)
            status = pool.alloc_region(1)

            await header.write(0, int(0).to_bytes(4, 'little'))
            await header.write(8, int(1).to_bytes(8, 'little'))

            iovecs = [(0, False, header), (1, True, data), (2, True, status)]
            await self.queues[0].make_available(iovecs)
            await self.queues[0].do_notify()

async def driveDmaDev(socBus, buffer):
    await socBus.send_cycle([WBOp(0x8007, buffer.get_absolute_address(0), sel=15)])
    rand = random.Random(1234)
    while True:
        queue = (await socBus.send_cycle([WBOp(0x8000, None, sel=15)]))[0].datrd.to_unsigned()
        if queue == 0xffffffff:
            await Timer(1, 'us')
            continue
        assert queue == 6
        readLen = await buffer.read_word(2)
        writeLen = await buffer.read_dword(4)
        assert readLen >= 16
        assert writeLen >= 1
        inLen = readLen - 16
        outLen = writeLen - 1
        type = await buffer.read_dword(12)
        sector = await buffer.read_qword(20)
        assert type == 0
        assert outLen % 512 == 0
        await buffer.write(12, rand.randbytes(outLen))
        await buffer.write_word(12 + outLen, 0, ws=1)
        await buffer.write_dword(4, writeLen)
        await buffer.write_word(9, 3, ws=1)
        await socBus.send_cycle([WBOp(0x8000, queue, sel=15)])

@cocotb.test()
async def test(dut):
    Clock(dut.clk, 3, 'ns').start()
    Clock(dut.io_lane_clk, 10, 'ns').start()

    # Reset
    await FallingEdge(dut.clk)
    dut.reset.value = 1
    await Timer(1, 'us')
    await FallingEdge(dut.clk)
    dut.reset.value = 0
    await Timer(1, 'us')

    dut.io_control_pcie_sniffer_enable.value = False
    dut.io_control_pcie_sniffer_ring_start.value = 0x100000
    dut.io_control_pcie_sniffer_ring_end.value = 0x200000
    dut.io_control_pcie_sniffer_ring_read.value = 0x1fffe0

    # import debugpy
    # listen_host, listen_port = debugpy.listen(("localhost", 5679))
    # debugpy.wait_for_client()
    # breakpoint()

    socMem = AddressSpace(2**20)
    socPool = socMem.create_pool(0x1000)
    axi = AxiLiteSlave(AxiLiteBus.from_prefix(dut, "dma_bus"), dut.clk, dut.reset, socMem)
    axi.read_if.log.setLevel(logging.WARN)
    axi.write_if.log.setLevel(logging.WARN)

    wbMap = {'cyc': 'CYC', 'stb': 'STB', 'we': 'WE', 'adr': 'ADR', 'datwr': 'DAT_MOSI', 'datrd': 'DAT_MISO', 'ack': 'ACK'}
    setattr(Wishbone, "_optional_signals", {'sel': 'SEL'})
    socBus = WishboneMaster(dut, "io_soc_bus", dut.clk, width=32, signals_dict=wbMap)

    await setupNIC(dut)

    (rc, usp) = await setupPCIe(dut)

    await socBus.send_cycle([WBOp(0x5036, int(1), sel=3)])

    (devs, pool, vecs) = await enumPCIe(rc, usp)
    log.info("PCIe device enumeration done")

    blk = VirtioBlk(devs[3], vecs[3])
    cocotb.start_soon(blk.run(pool))
    dmaBuffer = socPool.alloc_region(2**17)
    cocotb.start_soon(driveDmaDev(socBus, dmaBuffer))

    for reset in range(4):
        await resetNIC(dut, logging.getLogger("nic"))

        nics: list[VirtioNet] = []
        for i in range(3):
            nic = VirtioNet(devs[i], vecs[i], i)
            await nic.run(pool, reset > 0)
            nics.append(nic)

        for t in range(10):
            await Timer(100, 'us')
            sec = (t+1)/10000
            rx = 0
            tx = 0
            for nic in nics:
                nic.report(sec)
                (qRx, qTx) = nic.getInOut()
                rx += qRx
                tx += qTx
            msg_tx = f"{tx / (1024 * 1024 * sec)} MiB/s"
            msg_rx = f"{rx / (1024 * 1024 * sec)} MiB/s"
            log.info(f"Total: TX {msg_tx}, RX {msg_rx}")

        for nic in nics:
            nic.stop()
