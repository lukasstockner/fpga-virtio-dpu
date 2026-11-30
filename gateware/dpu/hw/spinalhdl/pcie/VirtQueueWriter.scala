package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class WriteIovecAddReq(s: Settings)
    extends Bundle {
  // Which queue the iovec belongs to.
  val queue = UInt(s.queueBits)
  // Which slot the iovec belongs to.
  val slot = UInt(s.messageSlotBits)
  // The index of the iovec in the message.
  val index = UInt(s.descriptorBits)
  // The address of the iovec.
  val addr = UInt(64 bits)
  // The length of the iovec.
  val length = UInt(32 bits)
}

case class MessageWriteReq(s: Settings) extends Bundle {
  // Which queue to write to.
  val queue = UInt(s.queueBits)
  // Which function the queue belongs to.
  val func = UInt(8 bits)
  // Slot to write to.
  val slot = UInt(s.messageSlotBits)
  // Which offset to start writing at.
  val pos = UInt(32 bits)
  // How much data to write.
  val length = UInt(32 bits)
  // What data to write.
  val data = Bits(128 bits)
}

case class VirtioQueueWriter(s: Settings) extends Component {
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Stream of write commands.
    // Sender must place all fields on the bus, raise valid, and then hold both steady until ready is asserted.
    // The sender MUST NOT deassert valid throughout the transfer, and must send the full expected amount.
    val write = slave Stream (Fragment(MessageWriteReq(s)))

    // Channel for submitting iovec info.
    val iovecs = slave Flow (WriteIovecAddReq(s))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)
  io.req.setIdle()
  io.rsp.setBlocked()
  io.write.setBlocked()

  // Holds available write iovecs for each slot.
  val iovec_addr_mem = Mem(UInt(64 bits), s.descriptorsPerMessage * s.messageSlotCount * s.numQueues)
  val iovec_length_mem = Mem(UInt(32 bits), s.descriptorsPerMessage * s.messageSlotCount * s.numQueues)

  val pushIndex = (io.iovecs.payload.queue ## io.iovecs.payload.slot ## io.iovecs.payload.index).asUInt
  iovec_addr_mem.write(pushIndex, io.iovecs.payload.addr, io.iovecs.valid)
  iovec_length_mem.write(pushIndex, io.iovecs.payload.length, io.iovecs.valid)

  val fsm = new StateMachine {
    // Which queue to write to.
    val writeQueue = Reg(UInt(s.queueBits))
    // Which slot to write to.
    val writeSlot = Reg(UInt(s.messageSlotBits))
    // Function that the queue belongs to.
    val writeFunc = Reg(UInt(8 bits))
    // Which of the iovecs of that message to write to.
    val writeVec = Reg(UInt(io.iovecs.payload.index.getBitsWidth bits))
    // Position to write to, relative to the start of `writeVec`.
    // Gets advanced as we write.
    val writePos = Reg(UInt(32 bits))
    // Amount of data to write. Gets reduced as we write.
    val writeLength = Reg(UInt(32 bits))

    val nextWriteQueue = CombInit(writeQueue)
    val nextWriteSlot = CombInit(writeSlot)
    val nextWriteVec = CombInit(writeVec)
    val iovecIndex = (nextWriteQueue ## nextWriteSlot ## nextWriteVec).asUInt
    val iovecAddr = iovec_addr_mem.readSync(iovecIndex)
    val iovecLength = iovec_length_mem.readSync(iovecIndex)

    val tlpLength = Reg(UInt(12 bits))

    // In the last cycle, we might not be able to write the full bus width (depending on iovec/page boundary).
    // Therefore, we need to keep the remainder of the data, and flush it out in the next write.
    // Since the remainder will only be a partial bus-width, we still need to read in new data, one part of
    // which will be used to form a full bus width while the other refills the register.
    // Throughout the second TLP, the amount of data in the register therefore stays the same until the last cycle.
    // There, we might either pull more data (if the amount to be written is larger than the register content)
    // or not (if the register is enough).
    val pendingData = Reg(Bits(128 bits)) init B(0)
    val pendingSize = Reg(UInt(4 bits)) init U(0)

    val idle = new State with EntryPoint {
      whenIsActive {
        when(io.write.valid) {
          // We need to get the data by next cycle, so take a shortcut.
          nextWriteQueue := io.write.payload.queue
          nextWriteSlot := io.write.payload.slot
          nextWriteVec := 0
          writeQueue := io.write.payload.queue
          writeSlot := io.write.payload.slot
          writeVec := 0
          writePos := io.write.payload.pos
          writeLength := io.write.payload.length
          writeFunc := io.write.payload.func
          pendingData.assignDontCare()
          pendingSize := U(0)
          goto(seekIovec)
        }
      }
    }
    val seekIovec = new State {
      whenIsActive {
        when(writePos < iovecLength) {
          // We are at the right iovec, so start writing.
          goto(sendHeader)
          // A single write request may not extend past the end of the page, and may not exceed MPS.
          // Additionally, of course we don't want to write past the end of the iovec.
          val targetAddr = iovecAddr + writePos
          val addrInPage = targetAddr(11 downto 0)
          val pageMaxLen = U"13'x1000" - addrInPage
          // Write length is minimum of pageMaxLen, iovecLength, writeLength and MPS
          // TODO: Pass in value of MPS instead of hardcoding
          // MPS (probably?) also includes padding bytes at the start, so account for those.
          val mps = U(128) - targetAddr(1 downto 0)
          tlpLength := pageMaxLen.min(mps).min(iovecLength.min(writeLength)).resized
        } otherwise {
          // Seek to the next iovec.
          writePos := writePos - iovecLength
          writeVec := writeVec + 1
          nextWriteVec := writeVec + 1
        }
      }
    }
    val prefixLength = Reg(UInt(2 bits)) // Number of padding bytes at the start of the write
    val sendHeader = new State {
      whenIsActive {
        when (tlpLength === U(0)) {
          io.err := U(2)
        }

        val targetAddr = iovecAddr + writePos

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := targetAddr(63 downto 2)
        // Same logic as in VirtQueueReader
        val prefixLen = targetAddr(1 downto 0)
        prefixLength := prefixLen
        val busLen = prefixLen + tlpLength
        desc.dwordCount := (busLen + U(3))(11 downto 2).resized
        desc.reqType := B"4'b0001"
        desc.poisoned := False
        desc.requesterFunc := writeFunc
        desc.requesterBus := U(0)
        desc.requesterIdEnable := False
        desc.tag := U(5)
        desc.completerFunc := U(0)
        desc.completerBus := U(0)
        desc.tc := B(0)
        desc.attrs.noSnoop := False
        desc.attrs.idBasedOrdering := False
        // Buffer must be valid from when it was made available to when we mark it used,
        // so no need to enforce ordering here - we know we won't mark it used until this is done.
        // The completer specifically leaves RO clear so it won't overtake these writes.
        desc.attrs.relaxedOrdering := True
        desc.forceECRC := False

        io.req.valid := True
        io.req.payload.last := False
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        // Build first and last DW byte masks.
        io.req.payload.fragment.user.first_be := tlpLength.mux(
            0 -> B"4'b0000",
            1 -> B"4'b0001",
            2 -> B"4'b0011",
            3 -> B"4'b0111",
            default -> B"4'b1111"
          ) |<< prefixLen
        when(busLen > U(4)) {
          io.req.payload.fragment.user.last_be := busLen(1 downto 0).mux(
              0 -> B"4'b1111", // Write end is aligned
              1 -> B"4'b0001",
              2 -> B"4'b0011",
              3 -> B"4'b0111",
            )
        } otherwise {
          // Single-DW write
          io.req.payload.fragment.user.last_be := B"4'b0000"
        }

        when(io.req.fire) {
          writePos := writePos + tlpLength
          writeLength := writeLength - tlpLength
          goto(sendData)
        }
      }
    }

    val sendData: State = new State {
      whenIsActive {
        io.req.valid := True
        val usedData = Bool()
        val nextPendingData = Bits(128 bits)
        val nextPendingSize = UInt(4 bits)
        val busLen = tlpLength + prefixLength
        when (busLen > U(16)) {
          // We'll be sending another fragment after this.
          io.req.payload.last := False
          io.req.payload.fragment.keep_dw(0) := True
          io.req.payload.fragment.keep_dw(1) := True
          io.req.payload.fragment.keep_dw(2) := True
          io.req.payload.fragment.keep_dw(3) := True
        } otherwise {
          // This is the last fragment.
          io.req.payload.last := True
          io.req.payload.fragment.keep_dw(0) := True
          io.req.payload.fragment.keep_dw(1) := busLen > U(4)
          io.req.payload.fragment.keep_dw(2) := busLen > U(8)
          io.req.payload.fragment.keep_dw(3) := busLen > U(12)
        }

        val dataLength = tlpLength.min(U(16) - prefixLength) // Amount of data to send in this fragment
        when (dataLength <= pendingSize) {
          // We have enough pending data for this fragment, so use it and keep what remains (if any).
          usedData := False
          io.req.payload.fragment.data := pendingData |<< (prefixLength << 3)
          nextPendingData := pendingData |>> (dataLength << 3)
          nextPendingSize := pendingSize - dataLength.resize(4 bits)
        } otherwise {
          // We need more data than we have.
          usedData := True

          // We need dataLength bytes of data, and we already have pendingSize bytes, so we need
          // (dataLength - pendingSize) more bytes.
          // We're getting 16 bytes, so we'll have (16 - (dataLength - pendingSize)) left over.
          val keepSize = (U(16) - (dataLength - pendingSize)).resize(4 bits)
          // Move data to be sent up, and data to be saved down
          val rotated = io.write.payload.data.rotateLeft(pendingSize << 3)
          // Mask that selects the data to be sent
          val mask = B"128'xffffffffffffffffffffffffffffffff" |<< (pendingSize << 3)
          // Combine new data to be sent with pending data, and add padding if needed
          val toSend = (rotated & mask) | (pendingData & ~mask)
          io.req.payload.fragment.data := toSend |<< (prefixLength << 3)
          // Store next pending data (could set the part we just sent to dontCare, but meh)
          nextPendingData := io.write.payload.data.rotateLeft(keepSize << 3)
          nextPendingSize := keepSize
        }

        when(io.req.fire) {
          io.write.ready := usedData
          pendingData := nextPendingData
          pendingSize := nextPendingSize
          tlpLength := tlpLength - dataLength
          prefixLength := U(0) // Only applies to first fragment
          when(busLen > U(16)) {
            // Keep sending
          } elsewhen(writeLength =/= U(0)) {
            // Send another TLP.
            // TODO: We could save a cycle here by inlining the check
            // and directly going back to sendHeader.
            goto(seekIovec)
          } otherwise {
            goto(idle)
          }
        }
      }
    }
  }
}
