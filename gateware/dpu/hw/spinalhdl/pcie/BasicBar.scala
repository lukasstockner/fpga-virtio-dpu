package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.bus.wishbone._
import spinal.lib.misc.BinTools
import java.nio.file.Paths
import java.nio.file.Files

// Simplified version of PcieBar, which only support 1/2/4/8 byte reads/writes.
//
// virtio spec (4.1.3):
// Fields of different sizes are present in the device configuration regions. All 64-bit, 32-bit and 16-bit fields are little-endian.
// 64-bit fields are to be treated as two 32-bit fields, with low 32 bit part followed by the high 32 bit part.
// For device configuration access, the driver MUST use 8-bit wide accesses for 8-bit wide fields,
// 16-bit wide and aligned accesses for 16-bit wide fields and 32-bit wide and aligned accesses for 32-bit and 64-bit wide fields.
// For 64-bit fields, the driver MAY access each of the high and low 32-bit parts of the field independently.
//
// Note on address space:
// CommonCfg BAR region is 64B
// Notify BAR region is 4B (we use notify_off_multiplier = 0)
// ISR BAR region is 1B
// DeviceSpecific BAR region is ???
// - Net is 28B
// - Blk is 96B
// - Console is 12B
// - SCSI is 36B
// - GPU is 20B
// - Input is 136B
// - Crypto is 56B
// - Socket is 8B
// - FS is 44B
// - GPIO is 8B
// - SPI is 32B
// We use 4KB in the BAR for each, just in case (maps nicely to one page per cap for the host).
// However, internally we only use 8 bits of address, which should still be plenty (esp. since
// the bus is DW-addressed, so it's actually 1024B).
// On top of that, there's 4 bits for which region is being targeted (to have some space for expansion),
// as well as 8 bits for the function ID.
case class PcieBasicBars(s: Settings) extends Component {
  val io = new Bundle {
    val req = slave Stream (Fragment(TLP(TLP_CQ_User())))
    val rsp = master Stream (Fragment(TLP(TLP_CC_User())))

    val bus = master (new Wishbone(WishboneConfig(20, 32, selWidth=4)))

    val err = out port Reg(UInt(8 bits)) init U(0)

    val oprom_enable = in port Bool()
  }

  io.err := U(0)

  val requestDescriptor = Reg(PcieCQDescriptor())
  val requestUser = Reg(TLP_CQ_User())

  io.req.ready := False
  io.rsp.valid := False
  io.rsp.payload.last := False
  io.rsp.payload.fragment.data := B(0)
  io.rsp.payload.fragment.keep_dw := B(0)
  io.rsp.payload.fragment.user.discontinue := False
  io.rsp.payload.fragment.user.parity := B(0)

  val opromData = Bits(32 bits)
  if (s.opromPath.isEmpty()) {
    opromData := 0
  } else {
    val size = roundUp(Files.size(Paths.get(s.opromPath)), 4096) / 4
    val oprom = Mem(Bits(32 bits), size)
    BinTools.initRam(oprom, s.opromPath)
    opromData := Mux(io.oprom_enable, oprom.readSync(requestDescriptor.addressDW.resized, io.oprom_enable), B(0))
  }

  val activeRegion = UInt(4 bits)
  activeRegion := U(15)  // Invalid
  switch (requestDescriptor.bar) {
    is(U(1)) {
      switch (requestDescriptor.addressDW(10)) {
        is(False) {
          activeRegion := U(4)  // MSI-X vectors
        }
        is(True) {
          activeRegion := U(5)  // MSI-X PBA
        }
      }
    }
    is(U(2)) {
      switch (requestDescriptor.addressDW(11 downto 10)) {
        is(U(0)) {
          activeRegion := U(0)  // Common Config
        }
        is(U(1)) {
          activeRegion := U(1)  // Notify
        }
        is(U(2)) {
          activeRegion := U(2)  // ISR
        }
        is(U(3)) {
          activeRegion := U(3)  // Device Config
        }
      }
    }
  }
  val busActive = Reg(Bool()) init False
  val busWrite = Reg(Bool())
  val busData = Reg(Bits(32 bits))  // Dual-purpose: Data to be written, or data that was read
  io.bus.CYC := busActive
  io.bus.STB := busActive
  io.bus.WE := busWrite
  io.bus.ADR := (requestDescriptor.function ## activeRegion ## requestDescriptor.addressDW(7 downto 0)).asUInt
  io.bus.DAT_MOSI := busData
  io.bus.SEL := requestUser.first_be

  // Avoid stalling forever. After 15 cycles, drop the write or return dummy data.
  val busTimeout = Counter(15)

  val fsm = new StateMachine {
    val idle: State = new State with EntryPoint {
      whenIsActive {
        io.req.ready := True
        when(io.req.fire) {
          // DEBUG: Make sure this is actually the start of a packet
          when(!io.req.payload.fragment.user.sop) {
            io.err := U(2)
            goto(discardPacket)
          }
          when(!io.req.isFirst) {
            io.err := U(3)
            goto(discardPacket)
          }

          val firstBE = io.req.payload.fragment.user.first_be
          val lastBE = io.req.payload.fragment.user.last_be
          val desc = PcieCQDescriptor()
          desc.assignFromBits(io.req.payload.fragment.data)
          requestDescriptor := desc
          requestUser := io.req.payload.fragment.user

          switch (desc.reqType) {
            is (B"4'b0000", B"4'b0001") {
              // Memory R/W
              val isWrite = desc.reqType(0)

              val validBE = List(B"4'b1111", B"4'b1100", B"4'b0011", B"4'b0001", B"4'b0010", B"4'b0100", B"4'b1000", B"4'b0000")

              when (io.req.payload.last === isWrite) {
                // Reads must be descriptor-only, writes must have payload
                io.err := U(4)
                goto(discardPacket)
              } elsewhen (desc.dwordCount =/= U(1)) {
                // Max access is 32b at a time
                io.err := U(5)
                goto(sendUnsupportedRequest)
              } elsewhen (lastBE =/= B"4'x0") {
                // Max access is 32b at a time
                io.err := U(6)
                goto(sendUnsupportedRequest)
              } elsewhen (!validBE.map(_ === firstBE).orR) {
                // Invalid BE
                io.err := U(13)
                goto(sendUnsupportedRequest)
              } elsewhen (isWrite) {
                // Write
                when (firstBE === B"4'b0000") {
                  // Zero-length write, can ignore
                  goto(idle)
                } otherwise {
                  goto(handleWrite)
                }
              } otherwise {
                // Read
                when (firstBE === B"4'b0000") {
                  // Zero-length read, can reply whatever, so don't bother with bus request
                  goto(replyRead)
                } elsewhen (desc.bar === U(6)) {
                  goto(waitOpromRead)
                } otherwise {
                  goto(handleRead)
                }
              }
            }
            is (B"4'b1100", B"4'b1101", B"4'b1110") {
              // Unhandled (posted) message
              io.err := U(9)
              goto(discardPacket)
            }
            is (B"4'b1111") {
              // Reserved
              io.err := U(10)
              goto(discardPacket)
            }
            default {
              // Unhandled non-posted request type (e.g. IO, atomic, locked, config)
              io.err := U(11)
              goto(sendUnsupportedRequest)
            }
          }
        }
      }
    }
    val handleRead = new State {
      onEntry {
        busActive := True
        busWrite := False
        busTimeout.clear()
      }
      whenIsActive {
        when(io.bus.ACK) {
          busData := io.bus.DAT_MISO
          busActive := False
          goto(replyRead)
        } elsewhen (busTimeout.willOverflowIfInc) {
          busActive := False
          goto(sendUnsupportedRequest)
        } otherwise {
          busTimeout.increment()
        }
      }
    }
    val waitOpromRead: State = new State {
      whenIsActive {
        goto(replyRead)
      }
    }
    val replyRead: State = new State {
      whenIsActive {
        val desc = PcieCCDescriptor()
        desc.reserved1 := False
        desc.reserved2 := B(0)
        desc.reserved3 := B(0)
        desc.reserved4 := False
        desc.addressType := B"2'b00"
        desc.lockedRead := False
        desc.status := B"3'b000"
        desc.poisoned := False
        desc.completerFunc := requestDescriptor.function
        desc.completerBus := U(0)
        desc.completerIdEnable := False
        desc.forceECRC := False

        desc.requester := requestDescriptor.requester
        desc.tag := requestDescriptor.tag
        desc.tc := requestDescriptor.tc
        desc.attrs := requestDescriptor.attrs

        // Calculate lowerAddr
        when (requestUser.first_be(0)) {
          desc.lowerAddr(1 downto 0) := U"2'b00"
        } elsewhen (requestUser.first_be(1)) {
          desc.lowerAddr(1 downto 0) := U"2'b01"
        } elsewhen (requestUser.first_be(2)) {
          desc.lowerAddr(1 downto 0) := U"2'b10"
        } elsewhen (requestUser.first_be(3)) {
          desc.lowerAddr(1 downto 0) := U"2'b11"
        } otherwise {
          desc.lowerAddr(1 downto 0) := U"2'b00"
        }
        desc.lowerAddr(6 downto 2) := requestDescriptor.addressDW(4 downto 0)

        // Calculate remainingBytes.
        // Invalid BE patterns and zero-length reads were filtered out in init stage.
        switch (requestUser.first_be) {
          is (B"4'b1111") {
            desc.byteCount := U(4)  // 32b access
          }
          is (B"4'b1100", B"4'b0011") {
            desc.byteCount := U(2)  // 16b access
          }
          default {
            desc.byteCount := U(1)  // 8b access
          }
        }
        desc.dwordCount := U(1)

        io.rsp.valid := True
        io.rsp.payload.last := True
        val data = Mux(requestDescriptor.bar === U(6), opromData, busData)
        io.rsp.payload.fragment.data := data ## desc.asBits
        io.rsp.payload.fragment.keep_dw := B"4'xF"

        when (io.rsp.fire) {
          goto(idle)
        }
      }
    }
    val handleWrite = new State {
      whenIsActive {
        io.req.ready := True
        when(io.req.fire) {
          when (io.req.payload.last) {
            busData := io.req.payload.fragment.data(31 downto 0)
            goto(waitWrite)
          } otherwise {
            io.err := U(12)
            goto(discardPacket)
          }
          // TODO: Handle discontinue?
        }
      }
    }
    val waitWrite = new State {
      onEntry {
        busActive := True
        busWrite := True
        busTimeout.clear()
      }
      whenIsActive {
        when(io.bus.ACK || busTimeout.willOverflowIfInc) {
          busActive := False
          goto(idle)
        } otherwise {
          busTimeout.increment()
        }
      }
    }
    val sendUnsupportedRequest = new State {
      // We received an unsupported non-posted request, so generate a completion
      // with Unsupported Request status.
      whenIsActive {
        val desc = PcieCCDescriptor()
        desc.reserved1 := False
        desc.reserved2 := B(0)
        desc.reserved3 := B(0)
        desc.reserved4 := False
        desc.addressType := B"2'b00"
        desc.lockedRead := False
        desc.status := B"3'b001" // Unsupported Request
        desc.poisoned := False
        desc.completerFunc := requestDescriptor.function
        desc.completerBus := U(0)
        desc.completerIdEnable := False
        desc.forceECRC := False

        desc.lowerAddr := U(0)
        desc.byteCount := U(0)
        desc.dwordCount := U(0)
        desc.requester := requestDescriptor.requester
        desc.tag := requestDescriptor.tag
        desc.tc := requestDescriptor.tc
        desc.attrs := requestDescriptor.attrs

        val upperDW = B"8'x00" ## requestUser.tph_st_tag ## B"5'x00" ## requestUser.tph_type ## requestUser.tph_present ## requestUser.last_be ## requestUser.first_be

        io.rsp.valid := True
        io.rsp.payload.last := False
        io.rsp.payload.fragment.data := upperDW ## desc.asBits
        io.rsp.payload.fragment.keep_dw := B"4'xF"

        when (io.rsp.fire) {
          goto(sendUnsupportedRequest2)
        }
      }
    }
    val sendUnsupportedRequest2 = new State {
      // Follow-up to unsupportedRequest, sends the original descriptor
      whenIsActive {
        io.rsp.valid := True
        io.rsp.payload.last := True
        io.rsp.payload.fragment.data := requestDescriptor.asBits
        io.rsp.payload.fragment.keep_dw := B"4'xF"

        when (io.rsp.fire) {
          goto(idle)
        }
      }
    }
    val discardPacket = new State {
      // We decided to not care about this packet,
      // so just discard the data until the packet is done.
      whenIsActive {
        io.req.ready := True
        when (io.req.fire && io.req.payload.last) {
          goto(idle)
        }
      }
    }
  }
}
