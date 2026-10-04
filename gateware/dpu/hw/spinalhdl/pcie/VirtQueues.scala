package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class VirtioQueueHandler(queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
  assert((descPerMessage & (descPerMessage - 1)) == 0)
  assert((reassemblyBytes & (reassemblyBytes - 1)) == 0)
  val descIndexBits = BigInt(descPerMessage - 1).bitLength
  val reassemblyPosBits = BigInt(reassemblyBytes - 1).bitLength
  val numQueues = 1 << queueBits.value
  val io = new Bundle {
    val queue_size = master(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_msix_vector = master(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_desc = master(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_driver = master(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_device = master(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_enable = in Bits(numQueues bits)

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(queueBits))

    val pollerErr = out port UInt(8 bits)
    val readerErr = out port UInt(8 bits)
  }

  io.pollerErr := U(0)
  io.readerErr := U(0)

  case class ReadSlotEntry() extends Bundle {
    val addr = UInt(64 bits)
    val length = UInt(32 bits)
    val pos = UInt(reassemblyPosBits bits)
    val slot = UInt(1 bits)
  }

  // Default state for query channels when not driven by FSM
  io.queue_size.queue := U(0)
  io.queue_size.valid := False
  io.queue_msix_vector.queue := U(0)
  io.queue_msix_vector.valid := False
  io.queue_desc.queue := U(0)
  io.queue_desc.valid := False
  io.queue_driver.queue := U(0)
  io.queue_driver.valid := False
  io.queue_device.queue := U(0)
  io.queue_device.valid := False

  // Multiplex poll and reader requests. Poll has priority.
  val pollReq = Stream (Fragment(TLP(TLP_RQ_User())))
  val readerReq = Stream (Fragment(TLP(TLP_RQ_User())))
  StreamArbiterFactory.lowerFirst.noLock.onArgs(pollReq, readerReq) >> io.req

  // Demultiplex poll and reader responses by tag.
  val pollRsp = Stream (Fragment(TLP(TLP_RC_User())))
  val readerRsp = Stream (Fragment(TLP(TLP_RC_User())))
  val dispatcher = new Area {
    val active = Reg(Bool) init False
    val toPollReg = Reg(Bool)
    val toPoll = Bool()
    toPoll := toPollReg
    when (active && io.rsp.lastFire) {
      active := False
    }
    when (io.rsp.isFirst) {
      active := !io.rsp.isLast
      val desc = PcieRCDescriptor()
      desc.assignFromBits(io.rsp.payload.fragment.data(95 downto 0))
      toPoll := desc.tag === U(1)
      toPollReg := toPoll
      io.rsp.ready := Mux(toPoll, pollRsp.ready, readerRsp.ready)
      pollRsp.valid := io.rsp.valid & (toPoll === True)
      readerRsp.valid := io.rsp.valid & (toPoll === False)
    } otherwise {
      io.rsp.ready := active & Mux(toPoll, pollRsp.ready, readerRsp.ready)
      pollRsp.valid := io.rsp.valid & active & (toPoll === True)
      readerRsp.valid := io.rsp.valid & active & (toPoll === False)
    }
    pollRsp.payload := io.rsp.payload
    readerRsp.payload := io.rsp.payload
  }

  // Tracks whether we need to poll this queue
  val needsPoll = Reg(Bits(numQueues bits)) init B(0)
  when (io.queue_kick.fire) {
    needsPoll(io.queue_kick.payload) := True
  }

  /* To avoid blocking the single descriptor-poller that's shared across all VQs,
   * we keep it light and handle further processing elsewhere.
   *
   * Specifically, its only task is to poll VQs, write a list of read/write
   * iovecs into memories and signal when a full message is ready for processing.
   *
   * Then, the data reader will take care of issuing DMA reads for the read-type iovecs
   * into a reassembly memory, signal the message as ready for processing when data has arrived.
   *
   * At this point (either data reader is done, or message had no read-type iovecs) the VQ
   * has a message to be processed, and the downstream logic can take care of it.
   *
   * Once it has response data ready, it can stream it into the VirtioQueueHandler, which will
   * issue DMA writes to the write-type iovecs. Once the response is done, we write a used
   * descriptor into the VQ.
   *
   * Since read memories are quite resource-heavy (as they need to hold the entire data), they
   * are shared across all queues. We try reading descriptors, and when it turns out that they
   * contain a read-type iovec, we try to allocate a read memory. If there is none, the descriptor
   * is paused until one becomes available.
   * Meanwhile, write-only messages are generally pre-populated by the host, so we want to have them
   * ready for when the downstream device is ready to respond (e.g. because a NIC packet was received).
   * Therefore, write iovec memory is per-VQ, and the entire VQ is paused as long as its write iovec
   * memory is occupied. This way, we always have a few messages lined up.
   */

  // Holds incoming data from DMA reads of readable iovecs.
  // Has space for two full messages (one being read, one being processed).
  val reassemblyMem = Mem(Bits(128 bits), 2 * ((reassemblyBytes + 15)/16))
  // 0 = free, 1 = being filled, 2 = all reads queued, 3 = valid, 4 = being processed
  val reassemblyMemState = Vec.fill(2)(Reg(UInt(3 bits)) init U(0))
  val reassemblyMemFree = reassemblyMemState.map(_ === U(0)).orR

  // Tracks whether the given VQ is known to need a reassembly memory.
  val blockedByReassembly = Reg(Bits(numQueues bits)) init B(0)

  // Queue for DMA iovec read requests.
  val readQueue = StreamFifo(ReadSlotEntry(), 4)
  readQueue.io.push.payload.assignFromBits(B(0).resize(97 + reassemblyPosBits bits))
  readQueue.io.push.valid := False
  readQueue.io.pop.ready := False

  // Holds available write iovecs.
  // Has space for two full messages per queue (one being fetched, one being written).
  val writeDescriptorAddr = Mem(UInt(64 bits), descPerMessage * 2 * numQueues)
  val writeDescriptorLength = Mem(UInt(32 bits), descPerMessage * 2 * numQueues)
  // 0 = free, 1 = being filled, 2 = valid, 3 = being processed
  val writeDescriptorState = Vec.fill(numQueues)(Vec.fill(2)(Reg(UInt(2 bits)) init U(0)))
  // State 1 is also okay, means we're in the middle of a message, so we can keep polling the queue
  val writeDescriptorFree = writeDescriptorState.map(_.map(state => state === U(0) | state === U(1)).orR).asBits

  // Tracks which descriptor position to poll next within each queue.
  val queuePtrs = Mem(UInt(32 bits), numQueues)
  queuePtrs.init((0 until numQueues).map(_ => U(0)))

  // Whether VQs should be polled depends on:
  // - Whether the queue is even enabled
  // - Whether we got a kick for the VQ
  // - Whether we have space for write descriptors
  // - Whetver we need a reassembly buffer and, if yes, whether one is available
  val doPoll = io.queue_enable & needsPoll & writeDescriptorFree & (~blockedByReassembly | reassemblyMemFree.asBits.resized)

  // FSM for polling queues, reading descriptors and filling read/write iovec buffers.
  val poller = new StateMachine {
    // Which queue is being polled.
    val pollIndex = Reg(UInt(queueBits))
    // Host address of the queue's descriptors.
    val pollAddr = Reg(UInt(64 bits))
    // Content of the descriptor being read.
    val pollData = Reg(Bits(128 bits))
    // Which descriptor to poll.
    val queuePtr = queuePtrs.readSync(pollIndex)

    // Whether we're in the middle of a descriptor chain representing one message (= the previous descriptor had the NEXT flag)
    val inChain = Reg(Bool) init False

    // Whether we already picked a write iovec slot.
    val haveWriteSlot = Reg(Bool) init False
    // Which write iovec slot we picked.
    val writeSlot = Reg(UInt(1 bits))
    // Which position in the write iovec slot we last filled (in case of chained descriptors).
    val writeSlotPos = Reg(UInt(descIndexBits bits)) init U(0)

    // Whether we already picked a read data slot.
    val haveReadSlot = Reg(Bool) init False
    // Which read data slot we picked.
    val readSlot = Reg(UInt(1 bits))
    // Which position in the read data slot we're in.
    val readSlotPos = Reg(UInt(reassemblyPosBits bits)) init U(0)

    // Entry point state: Check if we have a chain to poll, and if yes, fetch its descriptor region address.
    val poll = new State with EntryPoint {
      whenIsActive {
        when (doPoll.orR) {
          val index = OHToUInt(OHMasking.first(doPoll))
          when (inChain) {
            // Don't change queue in the middle of a chain.
            // Report error if we'd otherwise attempt it, just in case.
            when (index =/= pollIndex) {
              io.pollerErr := U(14)
            }
            io.queue_desc.queue := pollIndex
          } otherwise {
            pollIndex := index
            io.queue_desc.queue := index
          }

          io.queue_desc.valid := True
          when (io.queue_desc.ready) {
            pollAddr := io.queue_desc.data
            goto(sendRequest)
          }
        }
      }
    }
    pollReq.valid := False
    pollReq.payload.last := False
    pollReq.payload.fragment.data := B(0)
    pollReq.payload.fragment.keep_dw := B(0)
    pollReq.payload.fragment.user.assignFromBits(B"62'b0")
    // Send a DMA read request to fetch the descriptor.
    val sendRequest = new State {
      whenIsActive {
        // Ensure pollAddr alignmenmt
        when (pollAddr(1 downto 0) =/= U(0)) {
          io.pollerErr := U(1)
        }

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := pollAddr(63 downto 2) + (queuePtr << 2)
        desc.dwordCount := U(4)
        desc.reqType := B"4'b0000"
        desc.poisoned := False
        desc.requesterFunc := U(0)
        desc.requesterBus := U(0)
        desc.tag := U(1)
        desc.completerFunc := U(0)
        desc.completerBus := U(0)
        desc.requesterIdEnable := False
        desc.tc := B(0)
        desc.attrs.noSnoop := False
        desc.attrs.idBasedOrdering := False
        desc.attrs.relaxedOrdering := True
        desc.forceECRC := False

        pollReq.valid := True
        pollReq.payload.last := True
        pollReq.payload.fragment.data := desc.asBits
        pollReq.payload.fragment.keep_dw := B"4'b1111"
        pollReq.payload.fragment.user.first_be := B"4'b1111"
        pollReq.payload.fragment.user.last_be := B"4'b1111"

        when (pollReq.fire) {
          goto(recvCompletion)
        }
      }
    }
    pollRsp.ready := False
    // Receive the DMA read completion's first fragment (header + one DW)
    val recvCompletion: State = new State {
      // Receive completion TLP descriptor and first DW
      whenIsActive {
        pollRsp.ready := True
        when (pollRsp.fire) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(pollRsp.payload.fragment.data(95 downto 0))

          // Sanity checks
          when (desc.lowerAddr =/= (pollAddr + (queuePtr << 4)).resized) {
            io.pollerErr := U(2)
          }
          when (desc.errorCode =/= B(0)) {
            io.pollerErr := U(3)
          }
          when (desc.byteCount =/= U(16)) {
            io.pollerErr := U(4)
          }
          when (~desc.requestCompleted) {
            io.pollerErr := U(5)
          }
          when (desc.dwordCount =/= U(4)) {
            io.pollerErr := U(6)
          }
          when (desc.status =/= B(0)) {
            io.pollerErr := U(7)
          }
          when (desc.poisoned) {
            io.pollerErr := U(8)
          }
          when (desc.tag =/= U(1)) {
            io.pollerErr := U(9)
          }
          when (pollRsp.payload.fragment.keep_dw =/= B"4'b1111") {
            io.pollerErr := U(10)
          }

          // We always request 4 DWs (one descriptor), and they're 16B-aligned,
          // so the host must respond in a single completion.
          // Therefore, we will have one DW of data here, and one in the next beat.
          pollData(31 downto 0) := pollRsp.payload.fragment.data(127 downto 96)
          goto(recvData)
        }
      }
    }
    // Receive the DMA read completion's second fragment (three DWs)
    val recvData = new State {
      whenIsActive {
        pollRsp.ready := True
        when (pollRsp.fire) {
          // Sanity checks
          when (pollRsp.payload.fragment.keep_dw =/= B"4'b0111") {
            io.pollerErr := U(11)
          }
          when (!pollRsp.payload.last) {
            io.pollerErr := U(12)
          }

          pollData(127 downto 32) := pollRsp.payload.fragment.data(95 downto 0)

          // Read queue size since we'll need it in the next state
          io.queue_size.valid := True
          io.queue_size.queue := pollIndex

          // To get here, we must have had one DW in the initial beat,
          // and we only read 4 total, so if we get 3 in the second beat, we're done.
          goto(handle)
        }
      }
    }
    // Process the descriptor we just read.
    val handle = new State {
      whenIsActive {
        // iovec address
        val descAddr = pollData(63 downto 0).asUInt
        // iovec length
        val descLen = pollData(95 downto 64).asUInt
        // Descriptor flags
        val flagNext = pollData(112)
        val flagWrite = pollData(113)
        val flagIndirect = pollData(113)
        val flagAvail = pollData(119)
        val flagUsed = pollData(127)

        val consumedDesc = Bool()
        consumedDesc := False

        when (io.queue_size.ready) {
          when (flagAvail === flagUsed) {
            // Descriptor is not available.
            // Should not happen in the middle of a chain.
            when (inChain) {
              io.pollerErr := U(13)
              inChain := False
            }
            needsPoll(pollIndex) := False
            goto(poll)
          } otherwise {
            // Descriptor is available.
            when (flagWrite) {
              // Descriptor holds writable iovec, so push it into a write slot.
              val index = UInt(queueBits.value + 1 + descIndexBits bits)
              when (!haveWriteSlot) {
                // Allocate a write slot.
                // We can only be here if at least one slot was free, so if 0 isn't, 1 must be.
                val slot = Mux(writeDescriptorState(pollIndex)(0) === U(0), U(0), U(1))
                when (writeDescriptorState(pollIndex)(slot) =/= U(0)) {
                  io.pollerErr := U(15)
                }

                writeSlot := slot
                haveWriteSlot := True
                index := (pollIndex ## slot ## U(0).resize(descIndexBits bits)).asUInt
                writeSlotPos := 0
                // If this is a single-write-descriptor message, immediately transition to valid, otherwise to filling
                writeDescriptorState(pollIndex)(slot) := Mux(flagNext, U"2'd1", U"2'd2")
              } otherwise {
                index := (pollIndex ## writeSlot ## (writeSlotPos + 1)).asUInt
                writeSlotPos := writeSlotPos + 1
              }
              writeDescriptorAddr.write(index, descAddr, ConditionalContext.isTrue())
              writeDescriptorLength.write(index, descLen, ConditionalContext.isTrue())

              // Write descriptor means we're done with read descriptors.
              // Therefore, if we have a read slot, mark it queue-complete.
              // This would also be done on the last descriptor in the chain, but this way
              // we start the DMA read a bit faster.
              when (haveReadSlot) {
                reassemblyMemState(readSlot) := U"3'd2"
              }

              consumedDesc := True
              goto(poll)
            } otherwise {
              // Descriptor holds readable iovec, so make sure we have a buffer for it and push to the read queue.
              readQueue.io.push.payload.addr := descAddr
              readQueue.io.push.payload.length := descLen
              when (haveReadSlot) {
                // We already have a read slot, so fill it.
                readQueue.io.push.payload.slot := readSlot
                readQueue.io.push.payload.pos := readSlotPos

                // Push into queue
                readQueue.io.push.valid := True
                when (readQueue.io.push.ready) {
                  // Advance read buffer position
                  val newSlotPos = readSlotPos + descLen.resized
                  when (newSlotPos < readSlotPos) {
                    // Overflow
                    io.pollerErr := U(16)
                  }
                  readSlotPos := newSlotPos

                  consumedDesc := True
                  goto(poll)
                }
              } elsewhen (reassemblyMemFree) {
                // We don't have a read slot yet, but there is a free one, so allocate it.
                // We can only be here if at least one slot was free, so if 0 isn't, 1 must be.
                val slot = Mux(reassemblyMemState(0) === U(0), U(0), U(1))
                when (reassemblyMemState(slot) =/= U(0)) {
                  io.pollerErr := U(17)
                }

                readQueue.io.push.payload.slot := slot
                readQueue.io.push.payload.pos := U(0)

                // Push into queue
                readQueue.io.push.valid := True
                when (readQueue.io.push.ready) {
                  haveReadSlot := True
                  readSlot := slot
                  readSlotPos := descLen.resized
                  // If this is a single-descriptor message, immediately transition to queue-complete, otherwise filling
                  reassemblyMemState(slot) := Mux(flagNext, U"3'd1", U"3'd2")
                  // Clearing here means we won't get blocked for the next read descriptor of this message,
                  // since technically the slot is no longer free now so doPoll would mask out the queue otherwise
                  blockedByReassembly(pollIndex) := False

                  consumedDesc := True
                  goto(poll)
                }
              } otherwise {
                // We don't have a read slot yet, and there is no free one, so re-queue with needsReassembly set.
                blockedByReassembly(pollIndex) := True
                // No need to clean up here, read descriptors must come first so we can't have a write slot yet
                when (haveWriteSlot) {
                  io.pollerErr := U(18)
                }
                goto(poll)
              }
            }

            // Advance to next descriptor, if we succesfully consumed this one (instead of e.g. failing to allocate a read buffer)
            when (consumedDesc) {
              val nextQueuePtr = queuePtr + 1
              queuePtrs.write(pollIndex, Mux(nextQueuePtr === io.queue_size.data, U(0), nextQueuePtr))
              when (!flagNext) {
                // No next descriptor -> we're done here.

                // Mark write slot as ready, if we had one (for more than one descriptor, otherwise see above)
                when (haveWriteSlot) {
                  writeDescriptorState(pollIndex)(writeSlot) := U"2'd2"
                }
                haveWriteSlot := False

                // Same for read (except queue-complete, not ready)
                when (haveReadSlot) {
                  reassemblyMemState(readSlot) := U"3'd2"
                }
                haveReadSlot := False
              }

              inChain := flagNext
            }
          }
        }
      }
    }
  }

  // FSM for performing DMA reads to load the data in readable iovecs.
  val reader = new StateMachine {
    val entry = Reg(ReadSlotEntry())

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
      val dwPos = entry.pos(reassemblyPosBits-1 downto 4)
      reassemblyMem.write((entry.slot ## dwPos).asUInt, writeCombinedData, ConditionalContext.isTrue(), writeCombinedMask)

      // Advance position
      entry.pos := entry.pos + writeLen

      // Remember pending data
      writePendingData := writeNextData
      writePendingMask := writeNextMask
    }

    // Entry point state: Wait for an iovec in the queue.
    val idle = new State with EntryPoint {
      whenIsActive {
        readQueue.io.pop.ready := True
        when (readQueue.io.pop.fire) {
          entry := readQueue.io.pop.payload
          goto(sendRequest)
        }
      }
    }
    readerReq.valid := False
    readerReq.payload.last := False
    readerReq.payload.fragment.data := B(0)
    readerReq.payload.fragment.keep_dw := B(0)
    readerReq.payload.fragment.user.assignFromBits(B"62'b0")
    // Send a DMA read request to read the data.
    // Each iovec might require multiple requests, so we might come back here a few times before returning to idle.
    val sendRequest = new State {
      whenIsActive {
        // TODO: Handle buffers that aren't DW-aligned!
        // Requires more complex DW-count logic, first/last_be logic, and rotation in receive code!
        when (entry.addr(1 downto 0) =/= U(0)) {
          io.readerErr := U(1)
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
        desc.attrs.idBasedOrdering := False
        // Buffer must be valid from when it was made available to when we mark it used,
        // so no need to enforce ordering here - we know we won't mark it used until this is done.
        desc.attrs.relaxedOrdering := True
        desc.forceECRC := False

        readerReq.valid := True
        readerReq.payload.last := True
        readerReq.payload.fragment.data := desc.asBits
        readerReq.payload.fragment.keep_dw := B"4'b1111"
        // Build first and last DW byte masks.
        switch(readLen) {
          // Assumes DW alignment, so we only get a non-1111 mask if we only read less than one DW.
          is(U(0)) {
            // Should not happen
            io.readerErr := U(2)
            readerReq.payload.fragment.user.first_be := B"4'b0000"
          }
          is(U(1)) {
            readerReq.payload.fragment.user.first_be := B"4'b0001"
          }
          is(U(2)) {
            readerReq.payload.fragment.user.first_be := B"4'b0011"
          }
          is(U(3)) {
            readerReq.payload.fragment.user.first_be := B"4'b0111"
          }
          default {
            readerReq.payload.fragment.user.first_be := B"4'b1111"
          }
        }
        when (readLen > U(4)) {
          switch(readLen(1 downto 0)) {
            // Whole-DW read
            is(U(0)) {
              readerReq.payload.fragment.user.last_be := B"4'b1111"
            }
            // Partial-DW read, skip higher bytes
            is(U(1)) {
              readerReq.payload.fragment.user.last_be := B"4'b0001"
            }
            is(U(2)) {
              readerReq.payload.fragment.user.last_be := B"4'b0011"
            }
            is(U(3)) {
              readerReq.payload.fragment.user.last_be := B"4'b0111"
            }
          }
        } otherwise {
          // Single-DW read
          readerReq.payload.fragment.user.last_be := B"4'b0000"
        }

        when (readerReq.fire) {
          goto(recvCompletion)
        }
      }
    }
    val lastCompletion = Reg(Bool)  // Whether this completion is the last one for the current request.
    readerRsp.ready := False
    // Receive the first fragment (header + one DW) of a DMA read completion.
    // Each request might generate multiple completions, so we might come back here a few times before returning to sendRequest.
    val recvCompletion: State = new State {
      whenIsActive {
        readerRsp.ready := True
        when (readerRsp.fire) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(readerRsp.payload.fragment.data(95 downto 0))

          lastCompletion := desc.requestCompleted

          // Determine length.
          // We can't just use `desc.byteCount` because the read might be for e.g.
          // an address 2 bytes before an RCB, so we'd get 2 bytes followed by the rest
          // in another completion.
          val mask = readerRsp.payload.fragment.user.byte_en(15 downto 12)
          val dataLen = U(4) - CountLeadingZeroes(mask)

          // Write the first DW to our buffer
          writeLen := dataLen.resize(5 bits)
          writeData(31 downto 0) := readerRsp.payload.fragment.data(127 downto 96)
          writeEnable := True

          // Advance
          entry.addr := entry.addr + dataLen
          entry.length := entry.length - dataLen

          when (!readerRsp.payload.last) {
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
        readerRsp.ready := True
        when (readerRsp.fire) {
          // Determine length
          val mask = readerRsp.payload.fragment.user.byte_en(15 downto 0)
          val dataLen = U(16) - CountLeadingZeroes(mask)

          // Write to our buffer
          writeLen := dataLen
          writeData := readerRsp.payload.fragment.data
          writeEnable := True

          // Advance
          entry.addr := entry.addr + dataLen
          entry.length := entry.length - dataLen

          when (!readerRsp.payload.last) {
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
        writeEnable := True

        // Mark slot as ready, if all descriptors were queued
        when (reassemblyMemState(entry.slot) === U"3'd2") {
          reassemblyMemState(entry.slot) := U"3'd3"
        }

        // Slight optimization: Already attempt to pop the next iovec from the queue without going through idle.
        readQueue.io.pop.ready := True
        when (readQueue.io.pop.fire) {
          entry := readQueue.io.pop.payload
          goto(sendRequest)
        } otherwise {
          goto(idle)
        }
      }
    }
  }
}
