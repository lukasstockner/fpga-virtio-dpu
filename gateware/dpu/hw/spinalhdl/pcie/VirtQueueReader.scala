package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class IovecFetchReq[T <: Data](tagType: HardType[T], s: Settings) extends Bundle {
  // Address to read from.
  val addr = UInt(64 bits)
  // Length of data to read.
  val length = UInt(32 bits)
  // Opaque tag to use when signaling completion.
  val tag = tagType()
  // Position in the buffer to read into.
  val pos = UInt(s.readBufferBits)
  // Slot to read into.
  val slot = UInt(s.readSlotBits)
  // Function that the queue belongs to.
  val func = UInt(8 bits)
}

case class MessageReadReq(s: Settings) extends Bundle {
  // Slot to ready from
  val slot = UInt(s.readSlotBits)
  // The first 128b chunk to read
  val pos = UInt(s.readBufferBlockBits)
  // The last 128b chunks to read (inclusive)
  val end = UInt(s.readBufferBlockBits)
}

case class InflightReadInfo[T <: Data](tagType: HardType[T], s: Settings) extends Bundle {
  // Position in the buffer to read into.
  val pos = UInt(s.readBufferBits)
  // Slot to read into.
  val slot = UInt(s.readSlotBits)
  // Opaque tag to use when signaling completion.
  val tag = tagType()
  // Which request tag this belongs.
  val requestTag = UInt(s.concurrentReadRequestBits)
}

case class VirtioQueueReader[T <: Data](tagType: HardType[T], s: Settings) extends Component {
  val io = new Bundle {
    val tlp_rq = master Stream (Fragment(TLP(TLP_RQ_User())))
    val tlp_rc = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Channel to request a DMA data fetch into a buffer
    val fetch_req = slave Stream (IovecFetchReq(tagType, s))
    val fetch_rsp = master Flow (tagType)

    // Channel to read data from a buffer
    val read_req = slave Stream (MessageReadReq(s))
    val read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Supplies slot IDs to the poller (marks in-use on transfer)
    val next_slot = master Stream(UInt(s.readSlotBits))

    // Channel to receive commands to mark a slot as free
    val free_cmd = slave Flow (UInt(s.readSlotBits))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)
  io.tlp_rq.setIdle()
  io.tlp_rc.setBlocked()
  io.fetch_rsp.setIdle()

  // Queue for DMA iovec read requests.
  val requests = StreamFifo(IovecFetchReq(tagType, s), 4)
  requests.io.push << io.fetch_req
  requests.io.pop.setBlocked()

  // Holds incoming data from DMA reads of readable iovecs.
  // Has space for two full messages (one being read, one being processed).
  val reassembly = Mem(Bits(128 bits), s.readBufferCount * s.readBufferBlocks)
  val reassemblyUsed = Reg(Bits(s.readBufferCount bits)) init 0

  val nextSlot = OHToUInt(OHMasking.first(~reassemblyUsed))
  io.next_slot.valid := (~reassemblyUsed).orR
  // Only valid if at least one slot was free, so if 0 isn't, 1 must be.
  io.next_slot.payload := nextSlot
  when (io.next_slot.fire) {
    reassemblyUsed(nextSlot) := True
  }

  when (io.free_cmd.fire) {
    reassemblyUsed(io.free_cmd.payload) := False
  }

  val reading = Reg(Bool) init False
  val readingSlot = RegNextWhen(io.read_req.payload.slot, io.read_req.fire)
  val readingEnd = RegNextWhen(io.read_req.payload.end, io.read_req.fire)
  val readingPos = Reg(UInt(s.readBufferBlockBits))
  val readingNextPos = CombInit(readingPos)
  readingPos := readingNextPos
  io.read_req.ready := !reading
  when (io.read_req.fire) {
    readingNextPos := io.read_req.payload.pos
    reading := True
  }
  // Shortcut: Start read on first cycle, don't wait for register
  val readingCurEnd = Mux(reading, readingEnd, io.read_req.payload.end)
  val readingCurSlot = Mux(reading, readingSlot, io.read_req.payload.slot)
  val readingIdx = readingCurSlot ## readingNextPos.resize(reassembly.addressWidth - readingCurSlot.getWidth)
  io.read_rsp.payload.fragment := reassembly.readSync(readingIdx.asUInt, reading || io.read_req.fire)
  io.read_rsp.payload.last := readingPos === readingCurEnd
  io.read_rsp.valid := reading
  when (io.read_rsp.fire) {
    readingNextPos := readingPos + 1
    when (io.read_rsp.payload.last) {
      reading := False
    }
  }

  // For each request (MessageReadReq), we may end up sending multiple
  // reads over the PCIe bus. The host may complete them out of order,
  // and we need to know when the last one arrived.
  // Therefore, each request gets a tag, and we store the number of reads
  // that the request consists of, as well as the number already received.
  // It's not as easy as just counting up and down in a single register,
  // because we might issue later reads (and count up) while earlier reads
  // are already completing.
  val inflightRequestTags = Reg(Bits(s.numConcurrentReadRequests bits)) init 0
  val inflightRequestTotalReads = Vec.fill(s.numConcurrentReadRequests)(Reg(UInt(s.concurrentReadBits)))
  val inflightRequestDoneReads = Vec.fill(s.numConcurrentReadRequests)(Reg(UInt(s.concurrentReadBits)))

  val availableReadTagQueue = StreamFifo(UInt(s.concurrentReadBits), s.numConcurrentReads)
  availableReadTagQueue.io.push.setIdle()
  availableReadTagQueue.io.pop.setBlocked()
  val inflightEntries = Mem(InflightReadInfo(tagType, s), s.numConcurrentReads)

  val issuer = new Area {
    val availableRequestTags = ~inflightRequestTags
    val newRequestTagReady = availableRequestTags.orR
    val newRequestReady = requests.io.pop.valid && newRequestTagReady
    val newReadTagReady = availableReadTagQueue.io.pop.valid

    val entryReg = Reg(IovecFetchReq(tagType, s))
    val requestTagReg = Reg(UInt(s.concurrentReadRequestBits))
    val totalReadReg = Reg(UInt(s.concurrentReadBits))
    val haveRequest = Reg(Bool) init False
    val entry = Mux(haveRequest, entryReg, requests.io.pop.payload)
    val requestTag = Mux(haveRequest, requestTagReg, OHToUInt(OHMasking.first(availableRequestTags)))
    val totalReadsInc = Mux(haveRequest, totalReadReg + 1, U(1))

    when ((haveRequest || newRequestReady) && newReadTagReady) {
      val readTag = availableReadTagQueue.io.pop.payload

      // A single read request may not extend past the end of the page, and may not exceed 512B (MRRS).
      // Additionally, of course we don't want to read past the end of the iovec.
      val addrInPage = entry.addr(11 downto 0)
      val pageMaxLen = U"13'x1000" - addrInPage
      // TODO: Pass in value of MRRS instead of hardcoding
      val mrrs = U(512)
      val readLength = pageMaxLen.min(mrrs).min(entry.length).resize(13 bits)
      when (readLength === U(0)) {
        io.err := U(2)
      }

      val nextEntry = CombInit(entry)
      nextEntry.allowOverride()
      nextEntry.addr := entry.addr + readLength
      nextEntry.pos := entry.pos + readLength
      nextEntry.length := entry.length - readLength

      val desc = PcieRQDescriptor()
      desc.addressType := B"2'b00"
      desc.addressDW := entry.addr(63 downto 2)
      // We may have a partial DW at the start and/or at the end due to alignment.
      // Therefore, to compute the total number, we
      // a) pretend that the padding bytes at the start are part of the request
      // b) round up to a full DW at the end
      // c) divide by 4
      val prefixLen = entry.addr(1 downto 0)
      val busLen = prefixLen + readLength
      desc.dwordCount := (busLen + U(3))(12 downto 2)
      desc.reqType := B"4'b0000"
      desc.poisoned := False
      desc.requesterFunc := entry.func
      desc.requesterBus := U(0)
      desc.requesterIdEnable := False
      desc.tag := U(16) + readTag.resize(8 bits)
      desc.completerFunc := U(0)
      desc.completerBus := U(0)
      desc.tc := B(0)
      desc.attrs.noSnoop := False
      // TODO: Should probably be enabled for all our TLPs (not just here)
      desc.attrs.idBasedOrdering := True
      // Buffer must be valid from when it was made available to when we mark it used,
      // so no need to enforce ordering here - we know we won't mark it used until this is done.
      desc.attrs.relaxedOrdering := True
      desc.forceECRC := False

      io.tlp_rq.valid := True
      io.tlp_rq.payload.last := True
      io.tlp_rq.payload.fragment.data := desc.asBits
      io.tlp_rq.payload.fragment.keep_dw := B"4'b1111"
      // Build first and last DW byte masks.
      io.tlp_rq.payload.fragment.user.first_be := readLength.mux(
          0 -> B"4'b0000",
          1 -> B"4'b0001",
          2 -> B"4'b0011",
          3 -> B"4'b0111",
          default -> B"4'b1111"
        ) |<< prefixLen
      when (busLen > U(4)) {
        io.tlp_rq.payload.fragment.user.last_be := busLen(1 downto 0).mux(
            0 -> B"4'b1111", // Read end is aligned
            1 -> B"4'b0001",
            2 -> B"4'b0011",
            3 -> B"4'b0111",
          )
      } otherwise {
        // Single-DW read
        io.tlp_rq.payload.fragment.user.last_be := B"4'b0000"
      }

      when (io.tlp_rq.fire) {
        // Use up an inflight read tag
        availableReadTagQueue.io.pop.ready := True
        // Remember info
        val info = InflightReadInfo(tagType, s)
        info.pos := entry.pos
        info.slot := entry.slot
        info.tag := entry.tag
        info.requestTag := requestTag
        inflightEntries.write(readTag, info, ConditionalContext.isTrue())

        // Use up the inflight request tag
        inflightRequestTags(requestTag) := True

        when (!haveRequest) {
          // First read of this request.

          // Pop from request buffer.
          requests.io.pop.ready := True

          // Init counters.
          inflightRequestDoneReads(requestTag) := U(0, s.concurrentReadBits)
          // Set all at first to avoid premature completion.
          inflightRequestTotalReads(requestTag).setAll()
        }

        // Check if we need to issue more requests
        when (nextEntry.length === 0) {
          // We're done.
          haveRequest := False
          // Set actual total-read count.
          inflightRequestTotalReads(requestTag) := totalReadsInc
        } otherwise {
          // Go for another round
          haveRequest := True
          entryReg := nextEntry
          requestTagReg := requestTag
          totalReadReg := totalReadsInc
        }
      }
    }
  }

  val receiver = new StateMachine {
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

    val writePosReg = Reg(UInt(s.readBufferBits))
    val writeSlotReg = Reg(UInt(s.readSlotBits))
    val writePos = CombInit(writePosReg)
    val writeSlot = CombInit(writeSlotReg)
    val nextWritePos = CombInit(writePos)

    val writePendingData = Reg(Bits(128 bits)) init B(0)  // Pending data for the next write.
    val writePendingMask = Reg(Bits(16 bits)) init B(0)  // Pending mask for the next write.
    when (writeEnable) {
      // Writes always go to `writePos`.
      // On write, we need to:
      // - Rotate writeData to align it (by writePos[3:0])
      // - Include pending data
      // - Write out the part that falls into the current 16B chunk, plus pending data
      // - If data falls outside the current 16B chunk, remember it
      // - Build a memory write by combining low part of writeData and high part of writePending
      // - Update writePending with the high part of writeData
      val writeMask = ~(B"16'xffff" |<< writeLen) // Mask with writeLen LSBs set
      val byteOffset = writePos(3 downto 0)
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
      val dwPos = writePos(writePos.high downto 4).resize(reassembly.addressWidth - writeSlot.getWidth)
      reassembly.write((writeSlot ## dwPos).asUInt, writeCombinedData, ConditionalContext.isTrue(), writeCombinedMask)

      // Advance position
      nextWritePos := writePos + writeLen

      // Remember pending data
      writePendingData := writeNextData
      writePendingMask := writeNextMask
    }
    writePosReg := nextWritePos

    val desc = PcieRCDescriptor()
    desc.assignFromBits(io.tlp_rc.payload.fragment.data(95 downto 0))

    val readTagReg = Reg(UInt(s.concurrentReadBits))
    val readTag = CombInit(readTagReg)
    val nextInfo = InflightReadInfo(tagType, s)
    val writeInfo = Bool()
    val info = inflightEntries.readWriteSync(readTag, nextInfo, True, writeInfo)
    nextInfo := info
    writeInfo := False

    // Entry point state: Fill up availableReadTagQueue
    val entry = new State with EntryPoint {
      val tag = Reg(UInt(s.concurrentReadBits)) init 0
      whenIsActive {
        availableReadTagQueue.io.push.payload := tag
        availableReadTagQueue.io.push.valid := True
        when (tag === s.numConcurrentReads-1) {
          goto(idle)
        } otherwise {
          tag := tag + 1
        }
      }
    }

    // Entry point state: Wait for an iovec in the queue.
    val idle = new State {
      whenIsActive {
        when (io.tlp_rc.valid) {
          // TODO: Assert tag(4)
          readTagReg := desc.tag(3 downto 0).resized
          readTag := desc.tag(3 downto 0).resized
          doLoadInfo := True
          goto(recvCompletion)
        }
      }
    }
    // Whether we want to load the write pos/slot from the info memory.
    // May be false if we just received another completion for this read,
    // since then the write won't have propagated yet.
    val doLoadInfo = Reg(Bool) init False
    val lastCompletion = Reg(Bool)  // Whether this completion is the last one for the current request.
    // Receive the first fragment (header + one DW) of a DMA read completion.
    // Each request might generate multiple completions, so we might come back here a few times before returning to sendRequest.
    val recvCompletion: State = new State {
      whenIsActive {
        io.tlp_rc.ready := True
        when (io.tlp_rc.fire) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(io.tlp_rc.payload.fragment.data(95 downto 0))

          lastCompletion := desc.requestCompleted

          // Determine length.
          // We can't just use `desc.byteCount` because the read might be for e.g.
          // an address 2 bytes before an RCB, so we'd get 2 bytes followed by the rest
          // in another completion.
          val mask = io.tlp_rc.payload.fragment.user.byte_en(15 downto 12)
          val dataLen = CountOne(mask)

          when (doLoadInfo) {
            writePos := info.pos
            writeSlot := info.slot
            writeSlotReg := info.slot
          }

          // Write the first DW to our buffer.
          // This might contain padding bytes if the read was non-aligned, so account for those.
          val prefixLen = CountTrailingZeroes(mask)
          writeLen := dataLen.resize(5 bits)
          writeData(31 downto 0) := io.tlp_rc.payload.fragment.data(127 downto 96) |>> (prefixLen << 3)
          writeEnable := True

          when (io.tlp_rc.payload.last) {
            // There's no more fragments, the one DW is all data we get for this completion.
            goto(done)
          } otherwise {
            // More data is coming, receive it.
            goto(recvData)
          }
        }
      }
    }
    // Receive data fragments of a DMA read completion.
    // Each completion might consist of several fragments, so we might come back here a few times before returning to recvCompletion.
    val recvData = new State {
      // Receive data section of completion TLP
      whenIsActive {
        io.tlp_rc.ready := True
        when (io.tlp_rc.fire) {
          // Determine length
          val mask = io.tlp_rc.payload.fragment.user.byte_en(15 downto 0)
          val dataLen = U(16) - CountLeadingZeroes(mask)

          // Write to our buffer
          writeLen := dataLen
          writeData := io.tlp_rc.payload.fragment.data
          writeEnable := True

          when (io.tlp_rc.payload.last) {
            // This was the last completion.
            goto(done)
          } otherwise {
            // More data is coming, receive it by staying in this state.
          }
        }
      }
    }
    val done = new State {
      whenIsActive {
        // Flush pending write
        writeEnable := True

        // Update info
        nextInfo.pos := nextWritePos
        writeInfo := True

        when (lastCompletion) {
          // Put tag back into the available queue.
          availableReadTagQueue.io.push.payload := readTagReg
          availableReadTagQueue.io.push.valid := True
          when (!availableReadTagQueue.io.push.ready) {
            io.err := U(1)
          }

          // Check if all reads for one request were served
          val nextInflightReq = inflightRequestDoneReads(info.requestTag) + 1
          inflightRequestDoneReads(info.requestTag) := nextInflightReq
          when (inflightRequestTotalReads(info.requestTag) === nextInflightReq) {
            // Signal request completion
            io.fetch_rsp.payload := info.tag
            io.fetch_rsp.valid := True
            // Free request tag
            inflightRequestTags(info.requestTag) := False
          }
        }

        // Slight optimization: Already attempt to read the next completion,
        // if it belongs to the same request. Otherwise we need a cycle
        // for the memory.
        val nextTag = desc.tag(6 downto 0).resized
        when (io.tlp_rc.valid && nextTag === readTagReg) {
          // TODO: Assert tag(4)
          doLoadInfo := False
          goto(recvCompletion)
        } otherwise {
          goto(idle)
        }
      }
    }
  }
}
