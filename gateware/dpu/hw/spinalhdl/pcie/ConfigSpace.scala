package spinalhdl.pcie

import spinalhdl.ip.PcieCfgMgmt

import spinal.core._
import spinal.lib._

case class ConfigSpaceAddress() extends Bundle {
  val reg = UInt(10 bits)
  val func = UInt(8 bits)
}

case class PcieConfigSpace() extends Component {
  val io = new Bundle {
    val addr = slave Stream(ConfigSpaceAddress())
    val value = master Flow(Bits(32 bits))
    val cfg_mgmt = master(PcieCfgMgmt())
  }

  /* PCI caps are arranged in a linked list, so the driver/OS must read them from
   * start to finish.
   * Since we see all configuration accesses, even to ranges we can't control, we
   * can track this process and arrange for the appropriate data to be presented
   * in the ranges we *can* control.
   *
   * In particular, the two relevant ranges are:
   * - 0xb0 - 0xbf (can return data via cfg_ext interface)
   * - 0x50 - 0x5f (unused MSI cap, can overwrite via cfg_mgmt interface)
   *   - 0x56 and 0x57 are reserved and return zero, but they happen to align
   *     with the two unused padding bytes in `virtio_pci_cap`.
   * Therefore, we arrange the capability linked list to bounce between those two
   * ranges, and use the access to the other range as the signal that the host has
   * moved on from the previous capability, so we can swap in the next one in that range.
   *
   * The Linux virtio-pci-modern driver also remembers the location of caps and re-reads
   * some of their fields later, but once again this happens in order, so we can use the
   * same scheme. DPDK and SPDK read and remember the entire cap in one go.
   *
   * Changing the 0x50 range must be done sequentially, but we can use accesses to the 0xb0
   * range to drive this process since they will precede it.
   *
   * Note that this doesn't implement VIRTIO_PCI_CAP_PCI_CFG, but the drivers don't appear
   * to use it, so for now that's good enough. It could be added easily enough.
   *
   * Also note that we're not assigning the caps in order - here, ISR comes before NOTIFY.
   * This is because VIRTIO_PCI_CAP_NOTIFY_CFG has an extra 32-bit field after it.
   * By putting it at 0xb0, this read will go into reserved space and return zero, which is
   * a valid value that works for us.
   * At 0x50, it would end up reading from the MSI-X cap.
   * Also, the Linux driver may re-read the notify cap with some delay, so it's easier if
   * is part of the "second round" that remains at the end.
   */

  // 0: VIRTIO_PCI_CAP_COMMON_CFG at 0xb0, VIRTIO_PCI_CAP_ISR_CFG at 0x50
  //    Triggered by reading 0x34 (indicates host is starting iteration over the caps)
  //    Triggered by reading 0xb0 while in stage 3 (indicates host has started offset/length read round)
  //    Host reads 0xb0 in this stage
  // 1: VIRTIO_PCI_CAP_NOTIFY_CFG at 0xb0, VIRTIO_PCI_CAP_ISR_CFG at 0x50
  //    Triggered by reading 0x50 while in stage 0 (indicates host has moved to the second cap)
  //    Host reads 0x50 in this stage
  // 2: VIRTIO_PCI_CAP_NOTIFY_CFG at 0xb0, VIRTIO_PCI_CAP_DEVICE_CFG at 0x50
  //    Triggered by reading 0xb0 while in stage 1 (indicates host has moved to the third cap)
  //    Host reads 0xb0 in this stage
  // 3: VIRTIO_PCI_CAP_COMMON_CFG at 0xb0, VIRTIO_PCI_CAP_DEVICE_CFG at 0x50
  //    Triggered by reading 0x50 while in stage 2 (indicates host has moved to the fourth cap)
  //    Host reads 0x50 in this stage
  val stages = Vec.fill(4)(Reg(UInt(2 bits)) init U(0))

  val capTypes = Vec(List(0x01, 0x03, 0x02, 0x04).map(B(_, 8 bits)))
  val capNext = Vec(List(0x50, 0xB0, 0x50, 0x00).map(B(_, 8 bits)))
  val capNextExt = Vec(List(0x4A0, 0x4C0, 0x4E0, 0x000).map(B(_, 12 bits)))
  val capLen = Vec(List(0x10, 0x10, 0x14, 0x10).map(B(_, 8 bits)))
  val capLenExt = Vec(List(0x014, 0x014, 0x018, 0x014).map(B(_, 12 bits)))
  val capOffset = Vec(List(0x0000, 0x2000, 0x1000, 0x3000).map(B(_, 32 bits)))

  io.value.valid := False
  io.value.payload := B"32'xffffffff"

  // Write our vendor-defined caps to the MSI cap region.
  // Triggered by a read to the 0xb0 range.
  val msiWriter = new Area {
    val func = Reg(UInt(2 bits))
    val cap = Reg(UInt(2 bits))
    val reg = Reg(UInt(2 bits)) init U(0)
    val active = Reg(Bool) init False

    io.cfg_mgmt.function_number := func.resize(8 bits)
    io.cfg_mgmt.addr := (U"8'x05" ## reg).asUInt
    io.cfg_mgmt.read := False
    // Deassert for a cycle after the done signal, then reassert if we're still active.
    io.cfg_mgmt.write := Reg(Bool) init False setWhen(active) clearWhen(io.cfg_mgmt.read_write_done)
    io.cfg_mgmt.write_data := reg.mux(
      // Type, Len, Next, Vndr
      0 -> capTypes(cap) ## B"8'x14" ## capNext(cap) ## B"8'x09",
      // Padding x2, ID, BAR. Same for all caps.
      1 -> B"16'xFFFF" ## B"8'x00" ## B"8'x02",
      // Offset in BAR (LE)
      2 -> capOffset(cap),
      // Length in BAR (LE). Same for all caps.
      3 -> B(0x1000),
    )
    io.cfg_mgmt.byte_enable := B"4'b1111"
    io.cfg_mgmt.debug_access := True
    when (io.cfg_mgmt.read_write_done) {
      when (reg === U(3)) {
        reg := U(0)
        active := False
      } otherwise {
        reg := reg + 1
      }
    }
  }

  // We stall responses while the MSI writer is active.
  io.addr.ready := !msiWriter.active

  // PCI legacy config space - only for PFs
  when (io.addr.fire && io.addr.payload.func < U(4)) {
    msiWriter.func := io.addr.payload.func(1 downto 0)

    val stage = stages(io.addr.payload.func(1 downto 0))

    val in_b0_range = io.addr.payload.reg(9 downto 2) === U(0x0B)
    val in_50_range = io.addr.payload.reg(9 downto 2) === U(0x05)

    // Stage transitions
    when (io.addr.payload.reg === U(12)) {
      // Reading CapPtr in common header => start writing ISR cap at 0x50
      stage := U"2'd0"
      msiWriter.cap := U(1)
      msiWriter.active := True
    } elsewhen (in_50_range && stage === U"2'd0") {
      // Reading ISR cap at 0x50 => start presenting notify cap at 0xb0
      stage := U"2'd1"
    } elsewhen (in_b0_range && stage === U"2'd1") {
      // Reading notify cap at 0xb0 => start writing device cap at 0x50
      stage := U"2'd2"
      msiWriter.cap := U(3)
      msiWriter.active := True
    } elsewhen (in_50_range && stage === U"2'd2") {
      // Reading device cap at 0x50 => start presenting common cap at 0xb0
      stage := U"2'd3"
    } elsewhen (in_b0_range && stage === U"2'd3") {
      // Reading common cap at 0xb0 => start writing ISR cap at 0x50
      stage := U"2'd0"
      msiWriter.cap := U(1)
      msiWriter.active := True
    }

    // Output value
    when (in_b0_range) {
      io.value.valid := True
      val presentCap = stage.mux(
        0 -> U(0),
        1 -> U(2),
        2 -> U(2),
        3 -> U(0),
      )
      io.value.payload := io.addr.payload.reg(1 downto 0).mux(
        // Type, Len, Next, Vndr
        0 -> capTypes(presentCap) ## capLen(presentCap) ## capNext(presentCap) ## B"8'x09",
        // Padding x2, ID, BAR. Same for all caps.
        1 -> B"32'xFFFF0002",
        // Offset in BAR (LE)
        2 -> capOffset(presentCap),
        // Length in BAR (LE). Same for all caps.
        3 -> B(0x1000),
      )
    }
  }

  // PCIe config space
  when (io.addr.fire && io.addr.payload.reg >= U(0x120) && io.addr.payload.reg < U(0x140)) {
    val cap = io.addr.payload.reg(4 downto 3)
    io.value.valid := True
    io.value.payload := io.addr.payload.reg(2 downto 0).mux(
      // NextPtr (12b), Rev (4b), Vndr (16b)
      0 -> capNextExt(cap) ## B"4'x1" ## B"16'x000B",
      // Len (12b), Rev (4b), Type (16b)
      1 -> capLenExt(cap) ## B"4'x1" ## capTypes(cap).resize(16 bits),
      // Padding x2, ID, BAR. Same for all caps.
      2 -> B"32'xFFFF0002",
      // Offset in BAR (LE)
      3 -> capOffset(cap),
      // Length in BAR (LE). Same for all caps.
      4 -> B(0x1000),
      default -> B(0),
    )
  }
}
