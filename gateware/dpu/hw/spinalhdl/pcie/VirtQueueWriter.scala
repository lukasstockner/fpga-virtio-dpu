package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class WriteIovecAddReq(queueBits: BitCount, descPerMessage: Int)
    extends Bundle {
  // Which queue the iovec belongs to.
  val queue = UInt(queueBits)
  // Which slot the iovec belongs to.
  val slot = UInt(1 bits)
  // The index of the iovec in the message.
  val index = UInt(BigInt(descPerMessage - 1).bitLength bits)
  // The address of the iovec.
  val addr = UInt(64 bits)
  // The length of the iovec.
  val length = UInt(32 bits)
}

case class MessageWriteReq(queueBits: BitCount) extends Bundle {
  // Which queue to write to.
  val queue = UInt(queueBits)
  // Slot to write to.
  val slot = UInt(1 bits)
  // Which offset to start writing at.
  val pos = UInt(32 bits)
  // How much data to write.
  val length = UInt(32 bits)
  // What data to write.
  val data = Bits(128 bits)
}

case class VirtioQueueWriter(queueBits: BitCount, descPerMessage: Int) extends Component {
  assert((descPerMessage & (descPerMessage - 1)) == 0)
  val numQueues = 1 << queueBits.value
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Stream of write commands.
    // Sender must place all fields on the bus, raise valid, and then hold both steady until ready is asserted.
    // The sender MUST NOT deassert valid throughout the transfer, and must send the full expected amount.
    val write = slave Stream (Fragment(MessageWriteReq(queueBits)))

    // Channel for submitting iovec info.
    val iovecs = slave Flow (WriteIovecAddReq(queueBits, descPerMessage))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)
  io.req.setIdle()
  io.rsp.setBlocked()
  io.write.setBlocked()

  // Holds available write iovecs for each slot.
  val iovec_addr_mem = Mem(UInt(64 bits), descPerMessage * 2 * numQueues)
  val iovec_length_mem = Mem(UInt(32 bits), descPerMessage * 2 * numQueues)

  val pushIndex = (io.iovecs.payload.queue ## io.iovecs.payload.slot ## io.iovecs.payload.index).asUInt
  iovec_addr_mem.write(pushIndex, io.iovecs.payload.addr, io.iovecs.valid)
  iovec_length_mem.write(pushIndex, io.iovecs.payload.length, io.iovecs.valid)

  val fsm = new StateMachine {
    // Which queue to write to.
    val writeQueue = Reg(UInt(queueBits))
    // Which slot to write to.
    val writeSlot = Reg(UInt(1 bits))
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

    val tlpLength = Reg(UInt(10 bits))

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
        } otherwise {
          // Seek to the next iovec.
          writePos := writePos - iovecLength
          writeVec := writeVec + 1
          nextWriteVec := writeVec + 1
        }
      }
    }
    val sendHeader = new State {
      whenIsActive {
        val targetAddr = iovecAddr + writePos

        // TODO: Handle buffers that aren't DW-aligned!
        when(targetAddr(1 downto 0) =/= U(0)) {
          io.err := U(1)
        }

        // A single write request may not extend past the end of the page, and may not exceed MPS.
        // Additionally, of course we don't want to write past the end of the iovec.
        // TODO: Make sure the optimizer skips the higher bits here
        val pageEnd = (targetAddr + U"13'x1000") & U"64'xFFFFFFFFFFFFF000"
        val pageMaxLen = (pageEnd - targetAddr).resize(32 bits)
        // TODO: Pass in value of MPS instead of hardcoding
        val maxLen = Mux(pageMaxLen >= U(128), U(128), pageMaxLen)
        val maxLen2 = Mux(maxLen >= iovecLength, iovecLength, maxLen)
        val writeLen = Mux(writeLength > maxLen2, maxLen2, writeLength)
        tlpLength := writeLen.resized

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := targetAddr(63 downto 2)
        desc.dwordCount := (writeLen + U(3))(12 downto 2) // Round up to DW
        desc.reqType := B"4'b0001"
        desc.poisoned := False
        desc.requesterFunc := U(0)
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
        switch(writeLen) {
          // Assumes DW alignment, so we only get a non-1111 mask if we only write less than one DW.
          is(U(0)) {
            // Should not happen
            io.err := U(2)
            io.req.payload.fragment.user.first_be := B"4'b0000"
          }
          is(U(1)) {
            io.req.payload.fragment.user.first_be := B"4'b0001"
          }
          is(U(2)) {
            io.req.payload.fragment.user.first_be := B"4'b0011"
          }
          is(U(3)) {
            io.req.payload.fragment.user.first_be := B"4'b0111"
          }
          default {
            io.req.payload.fragment.user.first_be := B"4'b1111"
          }
        }
        when(writeLen > U(4)) {
          switch(writeLen(1 downto 0)) {
            // Whole-DW write
            is(U(0)) {
              io.req.payload.fragment.user.last_be := B"4'b1111"
            }
            // Partial-DW write, skip higher bytes
            is(U(1)) {
              io.req.payload.fragment.user.last_be := B"4'b0001"
            }
            is(U(2)) {
              io.req.payload.fragment.user.last_be := B"4'b0011"
            }
            is(U(3)) {
              io.req.payload.fragment.user.last_be := B"4'b0111"
            }
          }
        } otherwise {
          // Single-DW write
          io.req.payload.fragment.user.last_be := B"4'b0000"
        }

        when(io.req.fire) {
          writePos := writePos + writeLen
          writeLength := writeLength - writeLen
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
        when (tlpLength > U(16)) {
          usedData := True
          io.req.payload.last := False
          io.req.payload.fragment.keep_dw(0) := True
          io.req.payload.fragment.keep_dw(1) := True
          io.req.payload.fragment.keep_dw(2) := True
          io.req.payload.fragment.keep_dw(3) := True

          // Move data to be sent up, and data to be saved down
          val rotated = io.write.payload.data.rotateLeft(pendingSize << 3)
          // Mask that selects the data to be sent
          val mask = B"128'xffffffffffffffffffffffffffffffff" |<< (pendingSize << 3)
          // Combine new data to be sent with pending data
          io.req.payload.fragment.data := (rotated & mask) | (pendingData & ~mask)
          // Store next pending data (could set the part we just sent to dontCare, but meh)
          nextPendingData := rotated
          // Pending size stays the same
          nextPendingSize := pendingSize
        } otherwise {
          io.req.payload.last := True
          io.req.payload.fragment.keep_dw(0) := True
          io.req.payload.fragment.keep_dw(1) := tlpLength > U(4)
          io.req.payload.fragment.keep_dw(2) := tlpLength > U(8)
          io.req.payload.fragment.keep_dw(3) := tlpLength > U(12)
          when (tlpLength <= pendingSize) {
            // We have enough data to finish the TLP, so use it and keep what remains (if any).
            usedData := False
            io.req.payload.fragment.data := pendingData
            nextPendingData := pendingData |>> (tlpLength << 3)
            nextPendingSize := pendingSize - tlpLength.resize(4 bits)
          } otherwise {
            // We need more data than we have.
            usedData := True
            // Use all pending data and (tlpLength - pendingSize) bytes of new data, keep the rest of the new data.
            val keepSize = (U(16) - (tlpLength - pendingSize)).resize(4 bits)
            // Move data to be sent to the correct spot
            val rotated = io.write.payload.data.rotateLeft(pendingSize << 3)
            // Mask that selects the data to be sent (and beyond that, but meh)
            val mask = B"128'xffffffffffffffffffffffffffffffff" |<< (pendingSize << 3)
            // Combine new data to be sent with pending data
            io.req.payload.fragment.data := (rotated & mask) | (pendingData & ~mask)
            // Store next pending data (could set the part we just sent to dontCare, but meh)
            nextPendingData := io.write.payload.data.rotateRight(keepSize << 3)
            nextPendingSize := keepSize
          }
        }

        when(io.req.fire) {
          io.write.ready := usedData
          pendingData := nextPendingData
          pendingSize := nextPendingSize
          tlpLength := tlpLength - U(16)
          when(tlpLength <= U(16)) {
            when(writeLength === U(0)) {
              goto(idle)
            } otherwise {
              // TODO: We could save a cycle here by inlining the check
              // and directly going back to sendHeader.
              goto(seekIovec)
            }
          }
        }
      }
    }
  }
}
