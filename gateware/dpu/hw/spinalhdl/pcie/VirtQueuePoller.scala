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
  // How many of the read iovecs are still outstanding
  val numOutstandingReadIovecs = UInt(s.descriptorBits + (1 bits))
  // Whether the message is fully polled
  val ready = Bool()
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
  val slot = UInt(s.messageSlotBits)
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
  // How many descriptors made up the message
  val numDesc = UInt(16 bits)
  // Which buffer ID the first descriptor had
  val id = UInt(16 bits)

  def toCompletion(queue: UInt, writeLength: UInt) : MessageCompleteReq = {
    val req = MessageCompleteReq(s)
    req.queue := queue
    req.numDesc := this.numDesc
    req.length := writeLength
    req.id := this.id
    req.messageSlot := this.messageSlot
    req.readSlot := this.readSlot
    req.hasReadSlot := this.hasReadSlot
    req
  }
}

case class PollSlotFreeReq(s: Settings) extends Bundle {
  // Which queue to free.
  val queue = UInt(s.queueBits)
  // Which slot to free.
  val slot = UInt(s.messageSlotBits)
}

case class VirtioQueuePoller(s: Settings) extends Component {
  val readTagType = ReadTag(s)
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Channel to request info about a particular queue
    val queue_info_req = master Stream (UInt(s.queueBits))
    val queue_info_rsp = slave Flow (VirtioQueueInfo())
    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(s.queueBits))

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(s.numQueues bits)

    val queue_reset = slave Stream (UInt(s.queueBits))
    // Used by the queue reset mechanism to free associated read buffers
    val read_free_cmds = master Stream (UInt(s.readSlotBits))

    // Channel to issue iovec read commands and receive completion info
    val fetch_req = master Stream (IovecFetchReq(readTagType, s))
    val fetch_rsp = slave Flow (readTagType)

    // Channel that provides the next free read buffer slot
    val next_read_slot = slave Stream(UInt(s.readSlotBits))

    // Channel to send write iovec info the Writer.
    val write_iovecs = master Flow (WriteIovecAddReq(s))

    // Channel to issue commands to mark a slot as free
    val free_cmds = slave Flow (PollSlotFreeReq(s))

    // Channel to resolve queue numbers to message info
    val info_req = slave Flow(UInt(s.queueBits))
    val info_rsp = master Stream(MessageInfo(s))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)

  val wrapCounter = Reg(Bits(s.numQueues bits))
  wrapCounter.init(wrapCounter.getAllTrue)

  io.queue_info_req.setIdle()
  io.fetch_req.setIdle()
  io.next_read_slot.setBlocked()
  io.write_iovecs.setIdle()
  io.read_free_cmds.setIdle()
  io.queue_reset.setBlocked()

  // Tracks whether we need to poll this queue.
  val needsPoll = Reg(Bits(s.numQueues bits)) init B(0)
  when (io.queue_kick.fire) {
    needsPoll(io.queue_kick.payload) := True
  }

  // Tracks which descriptor position to poll next within each queue.
  val queuePtrs = Mem(UInt(16 bits), s.numQueues)
  queuePtrs.init((0 until s.numQueues).map(_ => U(0)))
  val queuePtrWrite = queuePtrs.writePort()
  queuePtrWrite.setIdle()

  // Tracks whether the given VQ is known to need a reassembly memory.
  val blockedByReassembly = Reg(Bits(s.numQueues bits)) init B(0)

  // Tracks state of message slots.
  // Currently, we make space for full messages per queue.
  val slots = Vec.fill(s.numQueues)(Vec.fill(s.messageSlotCount)(Reg(MessageSlotEntry(s)).initZero()))
  val slotFree = slots.map(_.map(!_.ready).orR).asBits

  val slotQueues = (0 until s.numQueues).map(_ => StreamFifo(UInt(s.messageSlotBits), s.messageSlotCount)).toList
  val slotQueueFlush = Bits(s.numQueues bits)
  slotQueueFlush := B(0)
  slotQueues.zipWithIndex.foreach{case (queue, i) => queue.io.flush := slotQueueFlush(i)}
  val slotQueuePush = Vec.fill(s.numQueues)(Stream(UInt(s.messageSlotBits)))
  val slotQueuePop = Vec.fill(s.numQueues)(Stream(UInt(s.messageSlotBits)))
  slotQueuePush.zip(slotQueuePop).zip(slotQueues).foreach{ case ((push, pop), queue) => {
    queue.io.push << push
    queue.io.pop >> pop
    push.setIdle()
    pop.setBlocked()
  }}

  // Whether VQs should be polled depends on:
  // - Whether the queue is even enabled
  // - Whether we got a kick for the VQ
  // - Whether we have space for write descriptors
  // - Whetver we need a reassembly buffer and, if yes, whether one is available
  val doPoll = needsPoll & slotFree & (~blockedByReassembly | io.next_read_slot.valid.asBits #* s.numQueues)

  // The current message being polled. Technically we could already write to the slots memory,
  // but it's easier to keep a copy here.
  val message = Reg(MessageSlotEntry(s))
  // Helper to be able to refer to new values in the same cycle.
  val newMessage = CombInit(message)
  message := newMessage

  // Helpers for correctly incrementing/decrementing the outstanding read request count.
  val incOutstandingReads = Bool()
  incOutstandingReads := False
  val decOutstandingReads = Bool()
  decOutstandingReads := False
  when (incOutstandingReads && !decOutstandingReads) {
    newMessage.numOutstandingReadIovecs := message.numOutstandingReadIovecs + 1
  } elsewhen (decOutstandingReads && !incOutstandingReads) {
    newMessage.numOutstandingReadIovecs := message.numOutstandingReadIovecs - 1
  }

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

  // Resolve queue numbers to read slots
  val readySlot = slotQueuePop(io.info_req.payload).payload
  val infoSlot = slots(io.info_req.payload)(readySlot)
  io.info_rsp.payload.messageSlot := readySlot
  io.info_rsp.payload.hasReadSlot := infoSlot.hasReadSlot
  io.info_rsp.payload.readSlot := infoSlot.readSlot
  io.info_rsp.payload.readLen := infoSlot.readLen
  io.info_rsp.payload.writeLen := infoSlot.writeLen
  io.info_rsp.payload.numDesc := infoSlot.numDesc
  io.info_rsp.payload.id := infoSlot.id
  io.info_rsp.valid := io.info_req.valid && slotQueuePop(io.info_req.payload).valid
  slotQueuePop(io.info_req.payload).ready := io.info_rsp.fire
  io.queue_ready := slots.zip(slotQueuePop).map{ case (slots, pop) => pop.valid && slots(pop.payload).ready && slots(pop.payload).numOutstandingReadIovecs === U(0) }.asBits

  // Handle read request completions
  when(io.fetch_rsp.fire) {
    // Read completions are guaranteed to come *after* the request was issued.
    // However, they might arrive while another request is issued,
    // or while processing write iovecs, or after the message was
    // completely polled.
    // Additionally, they might arrive out of order.
    //
    // We detect whether the read is complete by tracking the number of outstanding
    // read requests.
    // However, as we might still be adding new read iovecs, this needs some
    // care regarding ordering.
    //
    // For this, we need to handle two cases: When the message is fully polled
    // and in `slots` vs. when it's still being polled.
    // We can distinguish between them through the `ready` flag in the slot.
    //
    // If the flag is set, we just compare the completion length to the total
    // read length and set the readReady flag accordingly.
    // Otherwise, the completion must be for the message currently being polled.
    // In that case, do the same for `newMessage`. This also handles the corner
    // case where the message is being written to `slots` in the same cycle.
    val tag = io.fetch_rsp.payload
    val slot = slots(tag.queue)(tag.slot)
    when (slot.ready) {
      // Message is ready, so write to slot.
      slot.numOutstandingReadIovecs := slot.numOutstandingReadIovecs - 1
    } otherwise {
      // Ensure this does indeed belong to the current message
      when (tag.queue =/= pollQueue) {
        io.err := U(19)
      }
      when (tag.slot =/= messageSlot) {
        io.err := U(20)
      }
      // Message is not ready, so we must still be polling it.
      decOutstandingReads := True
    }
  }

  when (io.free_cmds.fire) {
    val slot = slots(io.free_cmds.payload.queue)(io.free_cmds.payload.slot)
    slot.assignDontCare()
    slot.ready := False
  }

  val queueResetSlot = Reg(UInt(s.messageSlotBits))

  val poll_arbiter = StreamArbiterFactory.roundRobin.noLock.build((Bool), s.numQueues)
  poll_arbiter.io.inputs.foreach(_.payload.assignDontCare())
  poll_arbiter.io.inputs.zipWithIndex.foreach{case (s, q) => s.valid := doPoll(q)}
  poll_arbiter.io.output.setBlocked()

  val fsm = new StateMachine {
    val descriptorStart = Reg(Bits(32 bits))

    // Whether we're in the middle of a descriptor chain representing one message (= the previous descriptor had the NEXT flag)
    val inChain = Reg(Bool) init False

    // Entry point state: Check if we have a chain to poll, and if yes, fetch its descriptor region address.
    val poll: State = new State with EntryPoint {
      whenIsActive {
        when (io.queue_reset.valid) {
          wrapCounter(io.queue_reset.payload) := True
          needsPoll(io.queue_reset.payload) := False
          blockedByReassembly(io.queue_reset.payload) := False
          slotQueueFlush(io.queue_reset.payload) := True
          queueResetSlot := U(0)
          queuePtrWrite.valid := True
          queuePtrWrite.payload.address := io.queue_reset.payload
          queuePtrWrite.payload.data := U(0)
          goto(resetQueueSlot)
        } elsewhen (poll_arbiter.io.output.valid && io.queue_info_req.ready) {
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
            poll_arbiter.io.output.ready := True
          }

          io.queue_info_req.valid := True
          goto(queryInfo)
        }
      }
    }
    val resetQueueSlot = new State {
      whenIsActive {
        val slot = slots(io.queue_reset.payload)(queueResetSlot)
        when (slot.hasReadSlot) {
          io.read_free_cmds.payload := slot.readSlot
          io.read_free_cmds.valid := True
        }
        when (!slot.hasReadSlot || io.read_free_cmds.fire) {
          slot.ready := False
          when (queueResetSlot === U(s.messageSlotCount-1)) {
            io.queue_reset.ready := True
            goto(poll)
          } otherwise {
            queueResetSlot := queueResetSlot + 1
          }
        }
      }
    }
    val queryInfo = new State {
      whenIsActive {
        when (io.queue_info_rsp.valid && !io.queue_info_rsp.payload.enabled) {
          // Queue is disabled.
          when (inChain) {
            io.err := U(19)
            inChain := False
          }
          needsPoll(pollQueue) := False
          goto(poll)
        } elsewhen (io.queue_info_rsp.valid) {
          queueAddr := io.queue_info_rsp.payload.desc
          queueSize := io.queue_info_rsp.payload.size
          queueFunc := io.queue_info_rsp.payload.func

          when (!inChain) {
            // Allocate a write slot.
            messageSlot := OHToUInt(OHMasking.first(slots(pollQueue).map(!_.ready)))
            // Initialize slot.
            newMessage.numOutstandingReadIovecs := U(0)
            newMessage.numWriteIovecs := U(0)
            newMessage.ready.assignDontCare()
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
    io.req.setIdle()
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

        io.req.valid := True
        io.req.payload.last := True
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        io.req.payload.fragment.user.first_be := B"4'b1111"
        io.req.payload.fragment.user.last_be := B"4'b1111"

        when (io.req.fire) {
          goto(recvCompletion)
        }
      }
    }
    io.rsp.setBlocked()
    // Receive the DMA read completion's first fragment (header + one DW)
    val recvCompletion: State = new State {
      onExit {
        // Consume fragment on exit
        io.rsp.ready := True
      }
      // Receive completion TLP descriptor and first DW
      whenIsActive {
        when (io.rsp.valid) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(io.rsp.payload.fragment.data(95 downto 0))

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
          when (io.rsp.payload.fragment.keep_dw =/= B"4'b1111") {
            io.err := U(10)
          }

          // We always request 4 DWs (one descriptor), and they're 16B-aligned,
          // so the host must respond in a single completion.
          // Therefore, we will have one DW of data here, and one in the next beat.
          descriptorStart := io.rsp.payload.fragment.data(127 downto 96)
          goto(recvData)
        }
      }
    }
    // Receive the DMA read completion's second fragment (three DWs)
    val recvData = new State {
      val consumedDesc = Bool()
      consumedDesc := False
      val descriptor = PackedDescriptor()
      descriptor.assignDontCare()

      onExit {
        // Consume fragment on exit
        io.rsp.ready := True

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
            // Mark the slot as ready.
            newMessage.ready := True

            slots(pollQueue)(messageSlot) := newMessage
            slotQueuePush(pollQueue).payload := messageSlot
            slotQueuePush(pollQueue).valid := True
            // TODO: Assert push-queue ready
          }

          inChain := descriptor.flag_next
        }
      }
      whenIsActive {
        when (io.rsp.valid) {
          // Sanity checks
          when (io.rsp.payload.fragment.keep_dw =/= B"4'b0111") {
            io.err := U(11)
          }
          when (!io.rsp.payload.last) {
            io.err := U(12)
          }

          descriptor.assignFromBits(descriptorStart, 31, 0)
          descriptor.assignFromBits(io.rsp.payload.fragment.data(95 downto 0), 127, 32)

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

                io.write_iovecs.payload.addr := descriptor.addr
                io.write_iovecs.payload.length := descriptor.length
                io.write_iovecs.payload.queue := pollQueue
                io.write_iovecs.payload.slot := messageSlot
                io.write_iovecs.payload.index := iovecPos.resized
                io.write_iovecs.valid := True
              }

              consumedDesc := True
              goto(poll)
            } otherwise {
              // Descriptor holds readable iovec, so make sure we have a buffer for it and push to the read queue.
              io.fetch_req.payload.addr := descriptor.addr
              io.fetch_req.payload.length := descriptor.length
              io.fetch_req.payload.tag.queue := pollQueue
              io.fetch_req.payload.tag.slot := messageSlot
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
                  incOutstandingReads := True
                  when (newMessage.readLen < message.readLen) {
                    // Overflow
                    io.err := U(16)
                  }

                  consumedDesc := True
                  goto(poll)
                }
              } elsewhen (io.next_read_slot.valid) {
                // We don't have a read slot yet, but there is a free one, so allocate it.
                io.next_read_slot.ready := True

                // Pushing into the read queue might take a bit, but io.next_read_slot only fires one cycle.
                // Therefore, remember the slot, so we go down the haveReadSlot path next cycle.
                newMessage.hasReadSlot := True
                newMessage.readSlot := io.next_read_slot.payload
                // Clearing here means we won't get blocked for the next read descriptor of this message,
                // since technically the slot is no longer free now so doPoll would mask out the queue otherwise
                blockedByReassembly(pollQueue) := False

                // Try to push into the queue in the first cycle.
                io.fetch_req.valid := True
                io.fetch_req.payload.slot := io.next_read_slot.payload
                io.fetch_req.payload.pos := U(0)
                when (io.fetch_req.fire) {
                  newMessage.readLen := descriptor.length.resized
                  incOutstandingReads := True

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
