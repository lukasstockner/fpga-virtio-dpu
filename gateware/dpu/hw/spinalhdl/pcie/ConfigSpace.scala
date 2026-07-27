package spinalhdl.pcie

import spinalhdl.ip.PcieCfgMgmt

import spinal.core._
import spinal.lib._

// BIG TODO: FUNCTION AWARENESS
case class PcieConfigSpace() extends Component {
  val io = new Bundle {
    val addr = slave Stream(UInt(12 bits))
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
  val stage = Reg(UInt(2 bits)) init U(0)

  io.value.valid := False
  io.value.payload := B"32'xffffffff"

  // cfg_mgmt writes are driven by reads from the 0xb0 range.
  // This works since the host doesn't access a 0x50 field without previously
  // accessing the corresponding 0xb0 field.
  // TODO: It'd be more elegant to write the entire range after a stage transition
  // (while pausing request processing) to avoid this assumption.

  val cfg_mgmt_addr = Reg(UInt(12 bits)) init U"12'x050"
  val cfg_mgmt_data = Reg(Bits(32 bits)) init B"32'xffffffff"
  val cfg_mgmt_write = Reg(Bool) init False
  io.cfg_mgmt.function_number := B(0)
  io.cfg_mgmt.addr := cfg_mgmt_addr(11 downto 2).asBits
  io.cfg_mgmt.read := False
  io.cfg_mgmt.write := cfg_mgmt_write
  io.cfg_mgmt.write_data := cfg_mgmt_data
  io.cfg_mgmt.byte_enable := B"4'b1111"
  io.cfg_mgmt.debug_access := True
  when (io.cfg_mgmt.read_write_done) {
    cfg_mgmt_write := False
  }

  // We stall responses while still writing to cfg_mgmt.
  // Only process the next one after cfg_mgmt_write has been deasserted for a cycle.
  io.addr.ready := !cfg_mgmt_write

  when (io.addr.fire) {
    val nextStage = UInt(2 bits)
    nextStage := stage
    // Stage transitions
    switch (io.addr.payload) {
      is (U"12'x34") {
        // Reading CapPtr in common header => starting list walk
        nextStage := U(0)
      }
      is (U"12'x050", U"12'x054", U"12'x058", U"12'x05C") {
        when (stage === U(0)) {
          nextStage := U(1)
        }
        when (stage === U(2)) {
          nextStage := U(3)
        }
      }
      is (U"12'x0B0", U"12'x0B4", U"12'x0B8", U"12'x0BC") {
        when (stage === U(1)) {
          nextStage := U(2)
        }
        when (stage === U(3)) {
          nextStage := U(0)
        }
      }
    }
    stage := nextStage

    // Write cfg_mgmt (only in stages where 0x50 isn't accessed)
    when (nextStage === U(0) || nextStage === U(2)) {
      // Whether to write VIRTIO_PCI_CAP_ISR_CFG or VIRTIO_PCI_CAP_DEVICE_CFG
      val writeIsr = (nextStage === U(0))
      switch (io.addr.payload) {
        is (U"12'x0B0") {
          // Type, Len, Next, Vndr
          cfg_mgmt_write := True
          cfg_mgmt_addr := U"12'x050"
          cfg_mgmt_data := Mux(writeIsr, B"32'x0314B009", B"32'x04140009")
        }
        is (U"12'x0B4") {
          // Padding x2, ID, BAR
          // Same for all caps.
          cfg_mgmt_write := True
          cfg_mgmt_addr := U"12'x054"
          cfg_mgmt_data := B"32'xFFFF0002"
        }
        is (U"12'x0B8") {
          // Offset in BAR (LE)
          cfg_mgmt_write := True
          cfg_mgmt_addr := U"12'x058"
          cfg_mgmt_data := Mux(writeIsr, B"32'x00002000", B"32'x00003000")
        }
        is (U"12'x0BC") {
          // Length in BAR (LE)
          // Same for all caps.
          cfg_mgmt_write := True
          cfg_mgmt_addr := U"12'x05c"
          cfg_mgmt_data := B"32'x00001000"
        }
      }
    }

    // Output value
    io.value.valid := True
    // Whether to present VIRTIO_PCI_CAP_COMMON_CFG or VIRTIO_PCI_CAP_NOTIFY_CFG
    val presentCommon = (nextStage === U(0) || nextStage === U(3))
    switch (io.addr.payload) {
      is (U"12'x0C4") {
        cfg_mgmt_data := B"32'x43434343"
        cfg_mgmt_addr := U"12'x054"
        cfg_mgmt_write := True
      }
      is (U"12'x0C8") {
        cfg_mgmt_data := B"32'x44444444"
        cfg_mgmt_addr := U"12'x058"
        cfg_mgmt_write := True
      }
      is (U"12'x0CC") {
        cfg_mgmt_data := B"32'x45454545"
        cfg_mgmt_addr := U"12'x05C"
        cfg_mgmt_write := True
      }

      is (U"12'x0B0") {
        // Type, Len, Next, Vndr
        io.value.payload := Mux(presentCommon, B"32'x01105009", B"32'x02145009")
      }
      is (U"12'x0B4") {
        // Padding x2, ID, BAR
        // Same for all caps.
        io.value.payload := B"32'xFFFF0002"
      }
      is (U"12'x0B8") {
        // Offset in BAR (LE)
        io.value.payload := Mux(presentCommon, B"32'x00000000", B"32'x00001000")
      }
      is (U"12'x0BC") {
        // Length in BAR (LE)
        // Same for all caps.
        io.value.payload := B"32'x00001000"
      }

      // VIRTIO_PCI_CAP_COMMON_CFG
      is (U"12'x480") {
        // NextPtr (12b), Rev (4b), Vndr (16b)
        io.value.payload := B"32'x4A01000B"
      }
      is (U"12'x484") {
        // Len (12b), Rev (4b), Type (16b)
        io.value.payload := B"32'x01410001"
      }
      is (U"12'x48C") {
        // Offset in BAR (LE)
        io.value.payload := B"32'x00000000"
      }
      // VIRTIO_PCI_CAP_NOTIFY_CFG
      is (U"12'x4A0") {
        // NextPtr (12b), Rev (4b), Vndr (16b)
        io.value.payload := B"32'x4C01000B"
      }
      is (U"12'x4A4") {
        // Len (12b), Rev (4b), Type (16b)
        io.value.payload := B"32'x01810002"
      }
      is (U"12'x4AC") {
        // Offset in BAR (LE)
        io.value.payload := B"32'x00001000"
      }
      is (U"12'x4B4") {
        // notify_off_multiplier (LE)
        io.value.payload := B"32'x00000000"
      }
      // VIRTIO_PCI_CAP_ISR_CFG
      is (U"12'x4C0") {
        // NextPtr (12b), Rev (4b), Vndr (16b)
        io.value.payload := B"32'x4E01000B"
      }
      is (U"12'x4C4") {
        // Len (12b), Rev (4b), Type (16b)
        io.value.payload := B"32'x01410003"
      }
      is (U"12'x4CC") {
        // Offset in BAR (LE)
        io.value.payload := B"32'x00002000"
      }
      // VIRTIO_PCI_CAP_DEVICE_CFG
      is (U"12'x4E0") {
        // NextPtr (12b), Rev (4b), Vndr (16b)
        io.value.payload := B"32'x0001000B"
      }
      is (U"12'x4E4") {
        // Len (12b), Rev (4b), Type (16b)
        io.value.payload := B"32'x01410004"
      }
      is (U"12'x4EC") {
        // Offset in BAR (LE)
        io.value.payload := B"32'x00003000"
      }

      // Common
      is (U"12'x488", U"12'x4A8", U"12'x4C8", U"12'x4E8") {
        // Padding x2, ID, BAR
        io.value.payload := B"32'xFFFF0002"
      }
      is (U"12'x490", U"12'x4B0", U"12'x4D0", U"12'x4F0") {
        // Length in BAR (LE)
        io.value.payload := B"32'x00001000"
      }
    }
  }
}
