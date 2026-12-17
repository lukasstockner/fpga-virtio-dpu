package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class MessageSlotEntry(s: Settings) extends Bundle {
  // How many write iovecs we have (holds 0..descPerMessage, inclusive)
  val numWriteIovecs = UInt(s.descriptorBits + (1 bits))
  // How many read iovecs we have
  val numReadIovecs = UInt(s.descriptorBits + (1 bits))
  // Whether this message has a read slot
  val hasReadSlot = Bool()
  // Which read slot we're reading into (if any)
  val readSlot = UInt(s.readSlotBits)
  // How many descriptors made up the message
  val numDesc = UInt(16 bits)
  // Which buffer ID the first descriptor had
  val id = UInt(16 bits)
  // Total length of all readable iovecs
  val readLen = UInt(s.readBufferBits)
  // Total length of all writeable iovecs
  val writeLen = UInt(32 bits)
}

case class ReadTag(s: Settings) extends Bundle {
  val queue = UInt(s.queueBits)
  val slot = UInt(s.readSlotBits)
}

case class MessageInfo(s: Settings) extends Bundle {
  // Slot index for the VirtioQueuePoller
  val messageSlot = UInt(s.messageSlotBits)
  // Whether the message has any read data
  val hasReadSlot = Bool()
  // Slot index for the VirtioQueueReader
  val readSlot = UInt(s.readSlotBits)
  // Total length of all readable iovecs
  val readLen = UInt(s.readBufferBits)
  // Total length of all writeable iovecs
  val writeLen = UInt(32 bits)
  // How many descriptors made up the message.
  // 0 if the queue does not have a valid message.
  val numDesc = UInt(16 bits)
  // Which buffer ID the first descriptor had
  val id = UInt(16 bits)

  def toCompletion(queue: UInt, writeLength: UInt) : MessageCompleteCmd = {
    val req = MessageCompleteCmd(s)
    req.queue := queue
    req.numDesc := this.numDesc
    req.length := writeLength
    req.id := this.id
    req.messageSlot := this.messageSlot
    req.readSlot := this.readSlot
    req.hasReadSlot := this.hasReadSlot
    req
  }

  def valid: Bool = numDesc =/= 0
}

case class VirtioQueuePoller(s: Settings) extends Component {
  val readTagType = ReadTag(s)
  val io = new Bundle {
    val tlp_rq = master Stream (Fragment(TLP(TLP_RQ_User())))
    val tlp_rc = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Channel to request info about a particular queue
    val queue_info_req = master Stream (UInt(s.queueBits))
    val queue_info_rsp = slave Stream (VirtioQueueInfo())
    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(s.queueBits))

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(s.numQueues bits)

    val queue_reset = slave Stream (UInt(s.queueBits))

    // Channel to issue iovec read commands and receive completion info
    val fetch_req = master Stream (IovecFetchReq(readTagType, s))
    val fetch_rsp = slave Flow (readTagType)

    // Channel that provides the next free read buffer slot
    val reader_next_slot = slave Stream(UInt(s.readSlotBits))
    // Used by the queue reset mechanism to free associated read buffers
    val reader_free_cmd = master Stream (UInt(s.readSlotBits))

    // Channel to send write iovec info to the writer.
    val writer_iovec_cmd = master Flow (WriteIovecAddCmd(s))

    // Channel to mark messages as complete
    val complete_cmd = slave Flow (UInt(s.queueBits))

    // Channel to get the next message on the given queue
    val message_req = slave Stream(UInt(s.queueBits))
    val message_rsp = master Stream(MessageInfo(s))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)

  io.tlp_rq.setIdle()
  io.tlp_rc.setBlocked()
  io.queue_info_req.setIdle()
  io.queue_info_rsp.setBlocked()
  io.fetch_req.setIdle()
  io.reader_next_slot.setBlocked()
  io.writer_iovec_cmd.setIdle()
  io.reader_free_cmd.setIdle()
  io.queue_reset.setBlocked()
  io.message_req.setBlocked()
  io.message_rsp.setIdle()

  // Tracks whether we need to poll this queue.
  val needsPoll = Reg(Bits(s.numQueues bits)) init B(0)
  when (io.queue_kick.fire) {
    needsPoll(io.queue_kick.payload) := True
  }

  // Tracks the state of messages.
  val slots = Mem(MessageSlotEntry(s), s.numQueues * s.messageSlotCount)
  // FIFO pointers for `slots`.
  val slotWritePtr = Vec.fill(s.numQueues)(Reg(UInt(s.messageSlotBits+(1 bits))) init 0)
  val slotReadPtr = Vec.fill(s.numQueues)(Reg(UInt(s.messageSlotBits+(1 bits))) init 0)
  // The actual pointers use an additional MSB for wrap-around, for actual access we need to strip that.
  val slotWriteIdx = slotWritePtr.map(_(s.messageSlotBits.value-1 downto 0))
  val slotReadIdx = slotReadPtr.map(_(s.messageSlotBits.value-1 downto 0))

  // For full and empty FIFOs, the pointers coincide, so to tell the difference,
  // the usual trick is to keep an extra MSB which will differ iif the write pointer
  // is a full round ahead.
  val slotsFull = slotWritePtr.zip(slotReadPtr).map {
    case (write, read) => write === (read ^ (U(1) << s.messageSlotBits.value))
  }.asBits()
  val slotsEmpty = slotWritePtr.zip(slotReadPtr).map {
    case (write, read) => write === read
  }.asBits()

  // Read port for the slots memory, shared between info and readyChecker
  val slotsPort = slots.readSyncPort()
  slotsPort.cmd.setIdle()

  // Tracks how many reads were completed for that READ slot.
  val slotCompletedReads = Vec.fill(s.readBufferCount)(Reg(UInt(s.descriptorBits + (1 bits))) init 0)

  // Tracks whether queues have a message that's ready for processing.
  // This is true iif its slot FIFO contains at least one message, and the first
  // message either has no read slot or its issued read count matches the corresponding
  // slotCompletedReads.
  val queueReady = Reg(Bits(s.numQueues bits)) init 0
  io.queue_ready := queueReady
  // Since the queueReady condition depends on quite a few inputs, any of the following
  // might change it:
  // - Pushing a message to the FIFO
  //   - might make the queue ready (if reads are already done or there are none)
  //   - might keep the queue ready (if another message is first)
  // - Popping a message from the FIFO
  //   - might keep the queue ready (if the next message is also ready), or clear it
  // - Receiving a read completion
  //   - might make the queue ready (if it's the last outstanding read for the next message)
  // Updating it in all those places is not ideal (since it requires further memory reads etc),
  // so instead a central area takes care of checking it, and the other places just raise
  // a flag requesting that queue to be ready-checked.
  val queueNeedsReadyCheck = Reg(Bits(s.numQueues bits)) init 0

  // Tracks whether the queue is currently processing a message.
  // This is needed to simplify the reset logic - otherwise, we'd need a way to
  // tell the device implementation to drop an active message.
  // Alternatively, we could drop the corresponding writes and completes in the
  // respective components.
  val queueProcessingMessage = Reg(Bits(s.numQueues bits)) init 0

  // Handle info requests
  val messageInfo = new StateMachine {
    val queueReg = Reg(UInt(s.queueBits))
    val queue = CombInit(queueReg)
    queueReg := queue

    val ramPortInUse = CombInit(False)
    val req: State = new State with EntryPoint {
      whenIsActive {
        io.message_req.ready := True
        when (io.message_req.fire) {
          queue := io.message_req.payload
          when (!queueReady(queue)) {
            goto(rspNotReady)
          } otherwise {
            queueProcessingMessage(queue) := True
            goto(rspReady)
          }
        }
      }
    }
    val rspNotReady = new State {
      whenIsActive {
        io.message_rsp.payload.numDesc := 0
        io.message_rsp.payload.assignDontCareToUnasigned()
        io.message_rsp.valid := True
        when (io.message_rsp.fire) {
          goto(req)
        }
      }
    }
    val rspReady = new State {
      whenIsNext {
        slotsPort.cmd.valid := True
        // Resolve queue number to read slot
        val readySlot = slotReadIdx(queue)
        slotsPort.cmd.payload := (queue ## readySlot).asUInt
        ramPortInUse := True
      }
      whenIsActive {
        io.message_rsp.valid := True
        io.message_rsp.payload.messageSlot := slotReadIdx(queue)
        io.message_rsp.payload.hasReadSlot := slotsPort.rsp.hasReadSlot
        io.message_rsp.payload.readSlot := slotsPort.rsp.readSlot
        io.message_rsp.payload.readLen := slotsPort.rsp.readLen
        io.message_rsp.payload.writeLen := slotsPort.rsp.writeLen
        io.message_rsp.payload.numDesc := slotsPort.rsp.numDesc
        io.message_rsp.payload.id := slotsPort.rsp.id
        when (io.message_rsp.fire) {
          goto(req)
        }
      }
    }
  }

  // Check if queues have a message ready for processing
  val readyChecker = new Area {
    val needsCheck = queueNeedsReadyCheck & ~slotsEmpty

    // Don't read slot while free command is ongoing.
    // Otherwise, slotReadPtr might be advanced while this reads the old slot
    // and then wrongly marks the queue as ready based on it.
    // Also give priority to the info reader, since the read port is shared.
    val active = needsCheck.orR && !io.complete_cmd.fire && ~messageInfo.ramPortInUse

    val getQueue = OHToUInt(OHMasking.first(needsCheck))
    when (active) {
      slotsPort.cmd.valid := True
      // Resolve queue numbers to read slots
      slotsPort.cmd.payload := (getQueue ## slotReadIdx(getQueue)).asUInt

      // Reset in first cycle, in case it gets concurrently set again
      queueNeedsReadyCheck(getQueue) := False
    }
    val valid = RegNext(active)
    val setQueue = RegNextWhen(getQueue, active)
    when (valid) {
      val slot = slotsPort.rsp
      val writeOnly = !slot.hasReadSlot
      val readComplete = slot.numReadIovecs === slotCompletedReads(slot.readSlot)
      val isBeingReset = (io.queue_reset.valid && io.queue_reset.payload === setQueue)
      queueReady(setQueue) := (writeOnly || readComplete) && !isBeingReset
    }
  }

  // Handle free requests
  when (io.complete_cmd.fire) {
    val queue = io.complete_cmd.payload
    val ptr = slotReadPtr(queue)
    ptr := ptr + 1
    queueProcessingMessage(queue) := False
    // After readyChecker to override it during the same cycle
    queueReady(queue) := False
    queueNeedsReadyCheck(queue) := True
  }

  // Handle DMA read completions
  when(io.fetch_rsp.fire) {
    // Read completions are guaranteed to come *after* the request was issued.
    // However, they might arrive while another request is issued,
    // or while processing write iovecs, or after the message was
    // completely polled and pushed to the FIFO. Additionally, they might arrive
    // out of order.
    //
    // Therefore, the way to determine whether a message is completely read
    // is to compare the number of issued and completed reads. The former is
    // stored as part of the slot, while the latter is tracked in slotCompletedReads
    // (indexed by read slot to reduce the entries).
    //
    // When a completion arrives here, we need to increment the completion count
    // and compare to the issued count, but that's not as easy as it sounds since
    // a) reading the issued count requires a RAM read and b) the message might not
    // even be in the FIFO yet. And, of course, the completion might not belong
    // to the next message in line.
    //
    // Therefore, the comparison logic is its own area, and here we just flag that
    // the ready-checker should take a look at the respective queue. This might not
    // strictly be needed (e.g. if another message comes first in the FIFO), but
    // it's easy and it doesn't hurt.
    val tag = io.fetch_rsp.payload
    slotCompletedReads(tag.slot) := slotCompletedReads(tag.slot) + 1
    queueNeedsReadyCheck(tag.queue) := True
  }

  val fsm = new StateMachine {
    // Tracks which descriptor position to poll next within each queue.
    val queuePtrs = Mem(UInt(16 bits), s.numQueues)
    queuePtrs.init((0 until s.numQueues).map(_ => U(0)))
    val queuePtrWrite = queuePtrs.writePort()
    queuePtrWrite.setIdle()

    // Tracks wrap flag for queuePtrs
    val wrapCounter = Reg(Bits(s.numQueues bits))
    wrapCounter.init(wrapCounter.getAllTrue)

    // Which queue is being polled.
    val pollQueue = Reg(UInt(s.queueBits))
    // How many entries the queue holds.
    val queueSize = Reg(UInt(16 bits))
    // Host address of the queue's descriptors.
    val queueAddr = Reg(UInt(64 bits))
    // Function that the queue belongs to.
    val queueFunc = Reg(UInt(8 bits))
    // Which descriptor to poll.
    val queuePtr = queuePtrs.readSync(pollQueue)
    // Which write iovec slot we picked.
    val messageSlot = Reg(UInt(s.messageSlotBits))

    // Tracks whether the given VQ is known to need a reassembly memory.
    val blockedByReassembly = Reg(Bits(s.numQueues bits)) init B(0)

    // Whether VQs should be polled depends on:
    // - Whether the queue is even enabled
    // - Whether we got a kick for the VQ
    // - Whether we have space for write descriptors
    // - Whetver we need a reassembly buffer and, if yes, whether one is available
    val doPoll = needsPoll & ~slotsFull & (~blockedByReassembly | io.reader_next_slot.valid.asBits #* s.numQueues)

    // Stores the read result until we're done processing it
    val descriptorReg = Reg(PackedDescriptor())

    // Whether we're in the middle of a descriptor chain representing one message (= the previous descriptor had the NEXT flag)
    val inChain = Reg(Bool) init False

    val poll_arbiter = StreamArbiterFactory.roundRobin.noLock.build((Bool), s.numQueues)
    poll_arbiter.io.inputs.foreach(_.payload.assignDontCare())
    poll_arbiter.io.inputs.zipWithIndex.foreach{case (s, q) => s.valid := doPoll(q)}
    poll_arbiter.io.output.setBlocked()

    // The current message being polled. Technically we could already write to the slots memory,
    // but it's easier to keep a copy here.
    val message = Reg(MessageSlotEntry(s))
    // Helper to be able to refer to new values in the same cycle.
    val newMessage = CombInit(message)
    message := newMessage

    val slotsPort = slots.readWriteSyncPort()
    slotsPort.enable := False
    slotsPort.write := False
    slotsPort.address.assignDontCare()
    slotsPort.wdata.assignDontCare()

    // Entry point state: Check if we have a chain to poll, and if yes, fetch its descriptor region address.
    val poll: State = new State with EntryPoint {
      whenIsActive {
        when (io.queue_reset.valid && !queueProcessingMessage(io.queue_reset.payload)) {
          val queue = io.queue_reset.payload
          wrapCounter(queue) := True
          needsPoll(queue) := False
          blockedByReassembly(queue) := False
          queueReady(queue) := False
          queueNeedsReadyCheck(queue) := False

          queuePtrWrite.valid := True
          queuePtrWrite.payload.address := queue
          queuePtrWrite.payload.data := U(0)

          when (slotsEmpty(queue)) {
            io.queue_reset.ready := True
          } otherwise {
            // Pop first slot
            slotsPort.enable := True
            slotsPort.write := False
            slotsPort.address := (queue ## slotReadIdx(queue)).asUInt
            slotReadPtr(queue) := slotReadPtr(queue) + 1
            goto(resetQueueSlot)
          }
        } elsewhen (poll_arbiter.io.output.valid) {
          // TODO: Skip queue info poll if we still have its info stored.
          val index = poll_arbiter.io.chosen
          when (inChain) {
            // Don't change queue in the middle of a chain.
            // Report error if we'd otherwise attempt it, just in case.
            when (index =/= pollQueue) {
              io.err := U(14)
            }
            io.queue_info_req.payload := pollQueue
          } otherwise {
            pollQueue := index
            io.queue_info_req.payload := index
            poll_arbiter.io.output.ready := io.queue_info_req.fire
          }

          io.queue_info_req.valid := True
          when (io.queue_info_req.fire) {
            goto(queryInfo)
          }
        }
      }
    }
    // Pops messages from the respective FIFO and frees their read slots (if they have one)
    val resetQueueSlot = new State {
      whenIsActive {
        val queue = io.queue_reset.payload
        val slot = slotsPort.rdata
        when (slot.hasReadSlot) {
          io.reader_free_cmd.payload := slot.readSlot
          io.reader_free_cmd.valid := True
        }
        when (!slot.hasReadSlot || io.reader_free_cmd.fire) {
          when (slotsEmpty(queue)) {
            // Acknowledge reset as completed.
            io.queue_reset.ready := True
            goto(poll)
          } otherwise {
            // Pop next slot
            slotsPort.enable := True
            slotsPort.write := False
            slotsPort.address := (queue ## slotReadIdx(queue)).asUInt
            slotReadPtr(queue) := slotReadPtr(queue) + 1
          }
        }
      }
    }
    val queryInfo = new State {
      whenIsActive {
        io.queue_info_rsp.ready := True
        when (io.queue_info_rsp.fire) {
          when (!io.queue_info_rsp.payload.enabled) {
            // Queue is disabled.
            when (inChain) {
              io.err := U(19)
              inChain := False
            }
            needsPoll(pollQueue) := False
            goto(poll)
          } otherwise {
            queueAddr := io.queue_info_rsp.payload.desc
            queueSize := io.queue_info_rsp.payload.size
            queueFunc := io.queue_info_rsp.payload.func

            when (!inChain) {
              // Allocate a write slot.
              messageSlot := slotWriteIdx(pollQueue)
              // Initialize slot.
              newMessage.numReadIovecs := U(0)
              newMessage.numWriteIovecs := U(0)
              newMessage.hasReadSlot := False
              newMessage.readSlot.assignDontCare()
              newMessage.numDesc := U(0)
              newMessage.readLen := U(0)
              newMessage.writeLen := U(0)
              newMessage.id.assignDontCare()
            }

            goto(sendRequest)
          }
        }
      }
    }
    // Send a DMA read request to fetch the descriptor.
    val sendRequest = new State {
      whenIsActive {
        // Ensure queueAddr alignmenmt
        when (queueAddr(1 downto 0) =/= U(0)) {
          io.err := U(1)
        }

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := queueAddr(63 downto 2) + (queuePtr << 2)
        desc.dwordCount := U(4)
        desc.reqType := B"4'b0000"
        desc.poisoned := False
        desc.requesterFunc := queueFunc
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

        io.tlp_rq.valid := True
        io.tlp_rq.payload.last := True
        io.tlp_rq.payload.fragment.data := desc.asBits
        io.tlp_rq.payload.fragment.keep_dw := B"4'b1111"
        io.tlp_rq.payload.fragment.user.first_be := B"4'b1111"
        io.tlp_rq.payload.fragment.user.last_be := B"4'b1111"

        when (io.tlp_rq.fire) {
          goto(recvCompletion)
        }
      }
    }
    // Receive the DMA read completion's first fragment (header + one DW)
    val recvCompletion: State = new State {
      onExit {
        // Consume fragment on exit
        io.tlp_rc.ready := True
      }
      // Receive completion TLP descriptor and first DW
      whenIsActive {
        when (io.tlp_rc.valid) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(io.tlp_rc.payload.fragment.data(95 downto 0))

          // Sanity checks
          when (desc.lowerAddr =/= (queueAddr + (queuePtr << 4)).resized) {
            io.err := U(2)
          }
          when (desc.errorCode =/= B(0)) {
            io.err := U(3)
          }
          when (desc.byteCount =/= U(16)) {
            io.err := U(4)
          }
          when (~desc.requestCompleted) {
            io.err := U(5)
          }
          when (desc.dwordCount =/= U(4)) {
            io.err := U(6)
          }
          when (desc.status =/= B(0)) {
            io.err := U(7)
          }
          when (desc.poisoned) {
            io.err := U(8)
          }
          when (desc.tag =/= U(1)) {
            io.err := U(9)
          }
          when (io.tlp_rc.payload.fragment.keep_dw =/= B"4'b1111") {
            io.err := U(10)
          }

          // We always request 4 DWs (one descriptor), and they're 16B-aligned,
          // so the host must respond in a single completion.
          // Therefore, we will have one DW of data here, and one in the next beat.
          descriptorReg.assignFromBits(io.tlp_rc.payload.fragment.data(127 downto 96), 31, 0)
          goto(recvData)
        }
      }
    }
    // Receive the DMA read completion's second fragment (three DWs)
    val recvData = new State {
      val consumedDesc = Bool()
      consumedDesc := False
      val descriptor = CombInit(descriptorReg)

      // To avoid blocking the RC stream, we ack and store the data as soon as it arrives.
      val haveDataReg = Reg(Bool)
      val haveData = CombInit(haveDataReg)
      onEntry {
        haveDataReg := False
      }

      onExit {
        // Consume fragment on exit
        io.tlp_rc.ready := True

        // Advance to next descriptor, if we successfully consumed this one (instead of e.g. failing to allocate a read buffer)
        when (consumedDesc) {
          val nextQueuePtr = queuePtr + 1
          val wrapQueuePtr = Mux(nextQueuePtr === queueSize, U(0), nextQueuePtr)
          queuePtrWrite.valid := True
          queuePtrWrite.payload.address := pollQueue
          queuePtrWrite.payload.data := Mux(nextQueuePtr === queueSize, U(0), nextQueuePtr)
          when (nextQueuePtr === queueSize) {
            wrapCounter(pollQueue) := ~wrapCounter(pollQueue)
          }
          newMessage.numDesc := message.numDesc + 1
          when (!descriptor.flag_next) {
            // No next descriptor -> we're done here.
            // Push the slot.
            slots.write((pollQueue ## messageSlot).asUInt, newMessage, ConditionalContext.isTrue())
            slotWritePtr(pollQueue) := slotWritePtr(pollQueue) + 1
            when (slotsEmpty(pollQueue)) {
              when (newMessage.hasReadSlot) {
                queueNeedsReadyCheck(pollQueue) := True
              } otherwise {
                queueReady(pollQueue) := True
              }
            }
          }

          inChain := descriptor.flag_next
        }
      }
      whenIsActive {
        when (io.tlp_rc.valid) {
          // Sanity checks
          when (io.tlp_rc.payload.fragment.keep_dw =/= B"4'b0111") {
            io.err := U(11)
          }
          when (!io.tlp_rc.payload.last) {
            io.err := U(12)
          }
          when (haveDataReg) {
            io.err := U(15)
          }

          io.tlp_rc.ready := True
          haveDataReg := True
          haveData := True
          descriptorReg.assignFromBits(io.tlp_rc.payload.fragment.data(95 downto 0), 127, 32)
          descriptor.assignFromBits(io.tlp_rc.payload.fragment.data(95 downto 0), 127, 32)
        }

        when (haveData) {
          when (descriptor.flag_avail =/= wrapCounter(pollQueue) || descriptor.flag_used === wrapCounter(pollQueue)) {
            // Descriptor is not available.
            // Should not happen in the middle of a chain.
            when (inChain) {
              io.err := U(13)
              inChain := False
            }
            needsPoll(pollQueue) := False
            goto(poll)
          } otherwise {
            // Descriptor is available.

            // Last descriptor wins.
            newMessage.id := descriptor.id

            when (descriptor.flag_write) {
              // Descriptor holds writable iovec, so push it into a write slot.
              val iovecPos = message.numWriteIovecs
              // Discard iovecs beyond the supported amount.
              when (iovecPos < s.descriptorsPerMessage) {
                newMessage.numWriteIovecs := iovecPos + 1
                newMessage.writeLen := message.writeLen + descriptor.length.resized

                io.writer_iovec_cmd.payload.addr := descriptor.addr
                io.writer_iovec_cmd.payload.length := descriptor.length
                io.writer_iovec_cmd.payload.queue := pollQueue
                io.writer_iovec_cmd.payload.slot := messageSlot
                io.writer_iovec_cmd.payload.index := iovecPos.resized
                io.writer_iovec_cmd.valid := True
              }

              consumedDesc := True
              goto(poll)
            } otherwise {
              // Descriptor holds readable iovec, so make sure we have a buffer for it and push to the read queue.
              io.fetch_req.payload.addr := descriptor.addr
              io.fetch_req.payload.length := descriptor.length
              io.fetch_req.payload.tag.queue := pollQueue
              io.fetch_req.payload.tag.slot := newMessage.readSlot // May come from assignment below, hence newMessage
              io.fetch_req.payload.func := queueFunc
              when (message.hasReadSlot) {
                // We already have a read slot, so fill it.
                io.fetch_req.payload.slot := message.readSlot
                io.fetch_req.payload.pos := message.readLen

                // Push into queue
                io.fetch_req.valid := True
                when (io.fetch_req.fire) {
                  // Advance read buffer position
                  newMessage.readLen := message.readLen + descriptor.length.resized
                  newMessage.numReadIovecs := message.numReadIovecs + 1
                  when (newMessage.readLen < message.readLen) {
                    // Overflow
                    io.err := U(16)
                  }

                  consumedDesc := True
                  goto(poll)
                }
              } elsewhen (io.reader_next_slot.valid) {
                // We don't have a read slot yet, but there is a free one, so allocate it.
                io.reader_next_slot.ready := True

                // Pushing into the read queue might take a bit, but io.reader_next_slot only fires one cycle.
                // Therefore, remember the slot, so we go down the haveReadSlot path next cycle.
                newMessage.hasReadSlot := True
                newMessage.readSlot := io.reader_next_slot.payload
                // Clearing here means we won't get blocked for the next read descriptor of this message,
                // since technically the slot is no longer free now so doPoll would mask out the queue otherwise
                blockedByReassembly(pollQueue) := False
                slotCompletedReads(io.reader_next_slot.payload) := U(0, s.descriptorBits + (1 bits))

                // Try to push into the queue in the first cycle.
                io.fetch_req.valid := True
                io.fetch_req.payload.slot := io.reader_next_slot.payload
                io.fetch_req.payload.pos := U(0)
                when (io.fetch_req.fire) {
                  newMessage.readLen := descriptor.length.resized
                  newMessage.numReadIovecs := message.numReadIovecs + 1

                  consumedDesc := True
                  goto(poll)
                }
              } otherwise {
                // We don't have a read slot yet, and there is no free one, so re-queue with needsReassembly set.
                blockedByReassembly(pollQueue) := True
                when (message.numWriteIovecs =/= U(0)) {
                  io.err := U(18)
                }
                goto(poll)
              }
            }
          }
        }
      }
    }
  }
}
