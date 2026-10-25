package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class IovecFetchReq[T <: Data](tagType: HardType[T], reassemblyPosBits: BitCount) extends Bundle {
  // Address to read from.
  val addr = UInt(64 bits)
  // Length of data to read.
  val length = UInt(32 bits)
  // Opaque tag to use when signaling completion.
  val tag = tagType()
  // Position in the buffer to read into.
  val pos = UInt(reassemblyPosBits)
  // Slot to read into.
  val slot = UInt(1 bits)
}

case class IovecFetchRsp[T <: Data](tagType: HardType[T], reassemblyPosBits: BitCount) extends Bundle {
  // Tag of the corresponding request.
  val tag = tagType()
  // Length of data that is currently in the buffer.
  val pos = UInt(reassemblyPosBits)
}

case class MessageReadReq(reassemblyPosBits: BitCount) extends Bundle {
  // Slot to ready from
  val slot = UInt(1 bits)
  // The first 128b chunk to read
  val pos = UInt(reassemblyPosBits - (4 bits))
  // The last 128b chunks to read (inclusive)
  val end = UInt(reassemblyPosBits - (4 bits))
}

case class VirtioQueueReader[T <: Data](tagType: HardType[T], reassemblyBytes: Int, reassemblyPosBits: BitCount) extends Component {
  assert((reassemblyBytes & (reassemblyBytes - 1)) == 0)
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    val fetch_req = slave Stream (IovecFetchReq(tagType, reassemblyPosBits))
    val fetch_rsp = master Flow (IovecFetchRsp(tagType, reassemblyPosBits))

    val read_req = slave Stream (MessageReadReq(reassemblyPosBits))
    val read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Supplies slot IDs to the poller (marks in-use on transfer)
    val next_slot = master Stream(UInt(1 bits))

    // Channel to receive commands to mark a slot as free
    val free_cmds = slave Flow (UInt(1 bits))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)
  io.req.setIdle()
  io.rsp.setBlocked()
  io.fetch_rsp.setIdle()

  // Queue for DMA iovec read requests.
  val requests = StreamFifo(IovecFetchReq(tagType, reassemblyPosBits), 4)
  requests.io.push << io.fetch_req
  requests.io.pop.setBlocked()

  // Holds incoming data from DMA reads of readable iovecs.
  // Has space for two full messages (one being read, one being processed).
  val reassembly = Mem(Bits(128 bits), 2 * ((reassemblyBytes + 15)/16))
  val reassemblyFree = Vec.fill(2)(Reg(Bool) init True)

  val nextSlot = OHToUInt(OHMasking.first(reassemblyFree))
  io.next_slot.valid := reassemblyFree.orR
  // Only valid if at least one slot was free, so if 0 isn't, 1 must be.
  io.next_slot.payload := nextSlot
  when (io.next_slot.fire) {
    reassemblyFree(nextSlot) := False
  }

  when (io.free_cmds.fire) {
    reassemblyFree(io.free_cmds.payload) := True
  }

  val reading = Reg(Bool) init False
  val readingReq = Reg(MessageReadReq(reassemblyPosBits))
  io.read_req.ready := !reading
  when (io.read_req.fire) {
    readingReq := io.read_req.payload
    reading := True
  }
  val readingPos = readingReq.pos.resize(reassembly.addressWidth - readingReq.slot.getWidth)
  io.read_rsp.payload.fragment := reassembly.readSync((readingReq.slot ## readingPos).asUInt, reading)
  io.read_rsp.payload.last := readingReq.pos === readingReq.end
  io.read_rsp.valid := reading
  when (io.read_rsp.fire) {
    readingReq.pos := readingReq.pos + U(1)
    when (io.read_rsp.payload.last) {
      reading := False
    }
  }

  val fsm = new StateMachine {
    // TODO: Could maybe just use requests.io.pop.payload and only pop at the end?
    val entry = Reg(requests.io.pop.payloadType)

    // Helper for writing received data to our memory.
    //
    // The tricky part is realignment:
    // We might get writes at arbitrary byte positions, but can only perform one masked write per cycle.
    // We could just split unaligned data into two writes, but for a burst of full 16B beats, that would halve throughput.
    // Therefore, use a realignment register!
    // This reg is used to remember pending data. If we would need a second write, we put the leftover data in the register instead.
    // On the next write, we can then flush it out, because the alignment won't change - so, if we're e.g. 10B off, the first
    // write would store the first 6B and write the remaining 10B into the register.
    // Then, on the net write, we can take those 10B, plus the next first 6B, and issue a full write. Meanwhile, we put the next 10B
    // into the register.
    // This only needs a single extra cycle to flush the last partial data, which can overlap with another operation that doesn't write.

    val writeEnable = Bool()
    val writeData = Bits(128 bits)  // Data to be written. Always starts at the LSB (so, not rotated for alignment).
    val writeLen = UInt(5 bits)  // 0 - 16. Amount of data to be written. 0 means "flush pending"
    writeEnable := False
    writeData := B(0)
    writeLen := U(0)

    val writePendingData = Reg(Bits(128 bits)) init B(0)  // Pending data for the next write.
    val writePendingMask = Reg(Bits(16 bits)) init B(0)  // Pending mask for the next write.
    when (writeEnable) {
      // Writes always go to `entry.pos`.
      // On write, we need to:
      // - Rotate writeData to align it (by entry.pos[3:0])
      // - Include pending data
      // - Write out the part that falls into the current 16B chunk, plus pending data
      // - If data falls outside the current 16B chunk, remember it
      // - Build a memory write by combining low part of writeData and high part of writePending
      // - Update writePending with the high part of writeData
      val writeMask = ~(B"16'xffff" |<< writeLen) // Mask with writeLen LSBs set
      val byteOffset = entry.pos(3 downto 0)
      val writeRotatedData = writeData.rotateLeft(byteOffset << 3)
      val writeRotatedMask = writeMask.rotateLeft(byteOffset)
      // In the example above (byteOffset = 10), we now have
      // writeRotatedData[127:80] = writeData[47:0] and writeRotatedData[79:0] = writeData[127:48].
      // We want to write writeRotatedData[127:80] and store writeRotatedData[79:0].
      // Therefore, we need to mask writeRotatedData with 0xffffffffffff00000000000000000000.
      val writeDataSplit = B"128'xffffffffffffffffffffffffffffffff" |<< (byteOffset << 3)
      val writeMaskSplit = B"16'xffff" |<< byteOffset

      val writeNowData = writeRotatedData & writeDataSplit
      val writeNowMask = writeRotatedMask & writeMaskSplit
      val writeNextData = writeRotatedData & ~writeDataSplit
      val writeNextMask = writeRotatedMask & ~writeMaskSplit

      // Merge in the pending parts (guaranteed to not overlap)
      val writeCombinedData = writePendingData | writeNowData
      val writeCombinedMask = writePendingMask | writeNowMask

      // Perform write
      val dwPos = entry.pos(entry.pos.high downto 4).resize(reassembly.addressWidth - entry.slot.getWidth)
      reassembly.write((entry.slot ## dwPos).asUInt, writeCombinedData, ConditionalContext.isTrue(), writeCombinedMask)

      // Advance position
      entry.pos := entry.pos + writeLen

      // Remember pending data
      writePendingData := writeNextData
      writePendingMask := writeNextMask
    }

    // Entry point state: Wait for an iovec in the queue.
    val idle = new State with EntryPoint {
      whenIsActive {
        requests.io.pop.ready := True
        when (requests.io.pop.fire) {
          entry := requests.io.pop.payload
          goto(sendRequest)
        }
      }
    }
    // Send a DMA read request to read the data.
    // Each iovec might require multiple requests, so we might come back here a few times before returning to idle.
    val sendRequest = new State {
      whenIsActive {
        // TODO: Handle buffers that aren't DW-aligned!
        // Requires more complex DW-count logic, first/last_be logic, and rotation in receive code!
        when (entry.addr(1 downto 0) =/= U(0)) {
          io.err := U(1)
        }

        // A single read request may not extend past the end of the page, and may not exceed 512B (MRRS).
        // Additionally, of course we don't want to read past the end of the iovec.
        // TODO: Make sure the optimizer skips the higher bits here
        val pageEnd = (entry.addr + U"13'x1000") & U"64'xFFFFFFFFFFFFF000"
        val pageMaxLen = (pageEnd - entry.addr).resize(32 bits)
        // TODO: Pass in value of MRRS instead of hardcoding
        val maxLen = Mux(pageMaxLen >= U(512), U(512), pageMaxLen)
        val readLen = Mux(entry.length > maxLen, maxLen, entry.length)

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := entry.addr(63 downto 2)
        desc.dwordCount := (readLen + U(3))(12 downto 2)  // Round up to DW
        desc.reqType := B"4'b0000"
        desc.poisoned := False
        desc.requesterFunc := U(0)
        desc.requesterBus := U(0)
        desc.requesterIdEnable := False
        desc.tag := U(2)
        desc.completerFunc := U(0)
        desc.completerBus := U(0)
        desc.tc := B(0)
        desc.attrs.noSnoop := False
        // TODO: Should probably be enabled for all our TLPs (not just here)
        desc.attrs.idBasedOrdering := False
        // Buffer must be valid from when it was made available to when we mark it used,
        // so no need to enforce ordering here - we know we won't mark it used until this is done.
        desc.attrs.relaxedOrdering := True
        desc.forceECRC := False

        io.req.valid := True
        io.req.payload.last := True
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        // Build first and last DW byte masks.
        switch(readLen) {
          // Assumes DW alignment, so we only get a non-1111 mask if we only read less than one DW.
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
        when (readLen > U(4)) {
          switch(readLen(1 downto 0)) {
            // Whole-DW read
            is(U(0)) {
              io.req.payload.fragment.user.last_be := B"4'b1111"
            }
            // Partial-DW read, skip higher bytes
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
          // Single-DW read
          io.req.payload.fragment.user.last_be := B"4'b0000"
        }

        when (io.req.fire) {
          goto(recvCompletion)
        }
      }
    }
    val lastCompletion = Reg(Bool)  // Whether this completion is the last one for the current request.
    // Receive the first fragment (header + one DW) of a DMA read completion.
    // Each request might generate multiple completions, so we might come back here a few times before returning to sendRequest.
    val recvCompletion: State = new State {
      whenIsActive {
        io.rsp.ready := True
        when (io.rsp.fire) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(io.rsp.payload.fragment.data(95 downto 0))

          lastCompletion := desc.requestCompleted

          // Determine length.
          // We can't just use `desc.byteCount` because the read might be for e.g.
          // an address 2 bytes before an RCB, so we'd get 2 bytes followed by the rest
          // in another completion.
          val mask = io.rsp.payload.fragment.user.byte_en(15 downto 12)
          val dataLen = U(4) - CountLeadingZeroes(mask)

          // Write the first DW to our buffer
          writeLen := dataLen.resize(5 bits)
          writeData(31 downto 0) := io.rsp.payload.fragment.data(127 downto 96)
          writeEnable := True

          // Advance
          entry.addr := entry.addr + dataLen
          entry.length := entry.length - dataLen

          when (!io.rsp.payload.last) {
            // More data is coming, receive it.
            goto(recvData)
          } elsewhen (desc.requestCompleted) {
            // This was the last completion.
            when (entry.length === dataLen) {
              // We have all data.
              goto(done)
            } otherwise {
              // We need another read request.
              goto(sendRequest)
            }
          } otherwise {
            // Stay in this state and receive completion.
            // Can happen if the iovec starts one DW before an RCB.
          }
        }
      }
    }
    // Receive data fragments of a DMA read completion.
    // Each completion might consist of several fragments, so we might come back here a few times before returning to recvCompletion.
    val recvData = new State {
      // Receive data section of completion TLP
      whenIsActive {
        io.rsp.ready := True
        when (io.rsp.fire) {
          // Determine length
          val mask = io.rsp.payload.fragment.user.byte_en(15 downto 0)
          val dataLen = U(16) - CountLeadingZeroes(mask)

          // Write to our buffer
          writeLen := dataLen
          writeData := io.rsp.payload.fragment.data
          writeEnable := True

          // Advance
          entry.addr := entry.addr + dataLen
          entry.length := entry.length - dataLen

          when (!io.rsp.payload.last) {
            // More data is coming, receive it by staying in this state.
          } elsewhen (lastCompletion) {
            // This was the last completion.
            when (entry.length === dataLen) {
              // We have all data.
              goto(done)
            } otherwise {
              // We need another read request.
              goto(sendRequest)
            }
          } otherwise {
            // Receive next completion.
            goto(recvCompletion)
          }
        }
      }
    }
    val done = new State {
      whenIsActive {
        // Flush pending write
        writeEnable := (writePendingMask =/= B(0))

        // Signal request completion
        io.fetch_rsp.payload.tag := entry.tag
        io.fetch_rsp.payload.pos := entry.pos
        io.fetch_rsp.valid := True

        // Slight optimization: Already attempt to pop the next iovec from the queue without going through idle.
        requests.io.pop.ready := True
        when (requests.io.pop.fire) {
          entry := requests.io.pop.payload
          goto(sendRequest)
        } otherwise {
          goto(idle)
        }
      }
    }
  }
}
