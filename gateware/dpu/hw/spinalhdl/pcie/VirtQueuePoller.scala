package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class MessageSlotEntry(descPerMessage: Int) extends Bundle {
  // How many write iovecs we have (holds 0..descPerMessage, inclusive)
  val numWriteIovecs = UInt(BigInt(descPerMessage).bitLength bits)
  // Whether the slot is ready to be consumed by the downstream application
  val ready = Bool()
  // Whether this message has a read slot
  val hasReadSlot = Bool()
  // Which read slot we're reading into (if any)
  val readSlot = UInt(1 bits)
  // How many descriptors made up the message
  val numDesc = UInt(16 bits)
  // Which buffer ID the first descriptor had
  val id = UInt(16 bits)
  // TODO: Might also want to remember total read iovec length
}

case class VirtioQueuePoller(queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
  assert((descPerMessage & (descPerMessage - 1)) == 0)
  val descIndexBits = BigInt(descPerMessage - 1).bitLength
  val reassemblyPosBits = BigInt(reassemblyBytes).bitLength
  val numQueues = 1 << queueBits.value
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    val queue_enable = in Bits(numQueues bits)
    val queue_info = master(QueueQueryChannel(queueBits, VirtioQueueInfo()))
    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(queueBits))

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(numQueues bits)
    // Command that the current message of that VQ should be marked complete
    val queue_complete = slave Stream (UInt(queueBits))

    val read_queue = master Stream (ReadSlotEntry(reassemblyPosBits bits))
    val next_read_slot = slave Stream(UInt(1 bits))

    val complete_cmds = master Stream (CompleteEntry(queueBits))

    val err = out port UInt(8 bits)
  }

  io.err := U(0)

  io.queue_info.setIdle()
  io.read_queue.setIdle()
  io.next_read_slot.setBlocked()

  // Tracks whether we need to poll this queue.
  val needsPoll = Reg(Bits(numQueues bits)) init B(0)
  when (io.queue_kick.fire) {
    needsPoll(io.queue_kick.payload) := True
  }

  // Tracks which descriptor position to poll next within each queue.
  val queuePtrs = Mem(UInt(16 bits), numQueues)
  queuePtrs.init((0 until numQueues).map(_ => U(0)))

  // Tracks whether the given VQ is known to need a reassembly memory.
  val blockedByReassembly = Reg(Bits(numQueues bits)) init B(0)

  // Tracks state of message slots.
  // Currently, we make space for full messages per queue.
  val slots = Vec.fill(numQueues)(Vec.fill(2)(Reg(MessageSlotEntry(descPerMessage)).initZero()))
  // Holds available write iovecs for each slot.
  val slotAddr = Mem(UInt(64 bits), descPerMessage * 2 * numQueues)
  val slotLength = Mem(UInt(32 bits), descPerMessage * 2 * numQueues)
  val slotFree = slots.map(_.map(!_.ready).orR).asBits
  val readySlot = slots.map(slots => Mux(slots(0).ready, U(0), U(1)))
  io.queue_ready := slots.map(_.map(_.ready).orR).asBits

  // Whether VQs should be polled depends on:
  // - Whether the queue is even enabled
  // - Whether we got a kick for the VQ
  // - Whether we have space for write descriptors
  // - Whetver we need a reassembly buffer and, if yes, whether one is available
  val doPoll = io.queue_enable & needsPoll & slotFree & (~blockedByReassembly | io.next_read_slot.valid.asBits.resized)

  val fsm = new StateMachine {
    // Which queue is being polled.
    val queueIdx = Reg(UInt(queueBits))
    // How many entries the queue holds.
    val queueSize = Reg(UInt(16 bits))
    // Host address of the queue's descriptors.
    val queueAddr = Reg(UInt(64 bits))
    // Content of the descriptor being read.
    val descriptor = Reg(PackedDescriptor())
    // Which descriptor to poll.
    val queuePtr = queuePtrs.readSync(queueIdx)

    // Whether we're in the middle of a descriptor chain representing one message (= the previous descriptor had the NEXT flag)
    val inChain = Reg(Bool) init False
    // How many decriptors make up the current message
    val numDesc = Reg(UInt(16 bits))
    // Which buffer ID the message's first descriptor had
    val firstId = Reg(UInt(16 bits))

    // Which write iovec slot we picked.
    val slot = Reg(UInt(1 bits))

    // NOTE: These values are also stored in the slot memory, but having them here is more efficient than needing to index all the time.
    // How many write iovecs we have.
    val numWriteIovecs = Reg(UInt(MessageSlotEntry(descPerMessage).numWriteIovecs.getBitsWidth bits))
    // Whether we already picked a read data slot.
    val haveReadSlot = Reg(Bool)
    // Which read data slot we picked.
    val readSlot = Reg(UInt(1 bits))
    // Which position in the read data slot we're in.
    val readSlotPos = Reg(UInt(reassemblyPosBits bits))

    // Entry point state: Check if we have a chain to poll, and if yes, fetch its descriptor region address.
    val poll = new State with EntryPoint {
      whenIsActive {
        when (doPoll.orR) {
          val index = OHToUInt(OHMasking.first(doPoll))
          when (inChain) {
            // Don't change queue in the middle of a chain.
            // Report error if we'd otherwise attempt it, just in case.
            when (index =/= queueIdx) {
              io.err := U(14)
            }
            io.queue_info.queue := queueIdx
          } otherwise {
            queueIdx := index
            io.queue_info.queue := index
          }

          io.queue_info.valid := True
          when (io.queue_info.ready) {
            queueAddr := io.queue_info.data.desc
            queueSize := io.queue_info.data.size

            when (!inChain) {
              // Allocate a write slot.
              // We can only be here if at least one slot was free, so if 0 isn't, 1 must be.
              slot := Mux(!slots(queueIdx)(0).ready, U(0), U(1))
              // Initialize slot.
              numWriteIovecs := U(0)
              haveReadSlot := False
              numDesc := U(0)
            }

            goto(sendRequest)
          }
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
      // Receive completion TLP descriptor and first DW
      whenIsActive {
        io.rsp.ready := True
        when (io.rsp.fire) {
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
          descriptor.assignFromBits(io.rsp.payload.fragment.data(127 downto 96), 31, 0)
          goto(recvData)
        }
      }
    }
    // Receive the DMA read completion's second fragment (three DWs)
    val recvData = new State {
      whenIsActive {
        io.rsp.ready := True
        when (io.rsp.fire) {
          // Sanity checks
          when (io.rsp.payload.fragment.keep_dw =/= B"4'b0111") {
            io.err := U(11)
          }
          when (!io.rsp.payload.last) {
            io.err := U(12)
          }

          descriptor.assignFromBits(io.rsp.payload.fragment.data(95 downto 0), 127, 32)

          // To get here, we must have had one DW in the initial beat,
          // and we only read 4 total, so if we get 3 in the second beat, we're done.
          goto(handle)
        }
      }
    }
    // Process the descriptor we just read.
    val handle = new State {
      whenIsActive {
        val consumedDesc = Bool()
        consumedDesc := False

        when (descriptor.flag_avail === descriptor.flag_used) {
          // Descriptor is not available.
          // Should not happen in the middle of a chain.
          when (inChain) {
            io.err := U(13)
            inChain := False
          }
          needsPoll(queueIdx) := False
          goto(poll)
        } otherwise {
          // Descriptor is available.

          when (!inChain) {
            firstId := descriptor.id
          }

          val newNumWriteIovecs = CombInit(numWriteIovecs) // Helper to get the new value (if applicable) below.
          when (descriptor.flag_write) {
            // Descriptor holds writable iovec, so push it into a write slot.
            val iovecPos = numWriteIovecs
            // Discard iovecs beyond the supported amount.
            when (iovecPos < descPerMessage) {
              numWriteIovecs := iovecPos + 1
              newNumWriteIovecs := iovecPos + 1

              val index = (queueIdx ## slot ## iovecPos.resize(descIndexBits)).asUInt
              slotAddr.write(index, descriptor.addr, ConditionalContext.isTrue())
              slotLength.write(index, descriptor.length, ConditionalContext.isTrue())
            }

            consumedDesc := True
            goto(poll)
          } otherwise {
            // Descriptor holds readable iovec, so make sure we have a buffer for it and push to the read queue.
            io.read_queue.payload.addr := descriptor.addr
            io.read_queue.payload.length := descriptor.length
            when (haveReadSlot) {
              // We already have a read slot, so fill it.
              io.read_queue.payload.slot := readSlot
              io.read_queue.payload.pos := readSlotPos

              // Push into queue
              io.read_queue.valid := True
              when (io.read_queue.ready) {
                // Advance read buffer position
                val newSlotPos = readSlotPos + descriptor.length.resized
                when (newSlotPos < readSlotPos) {
                  // Overflow
                  io.err := U(16)
                }
                readSlotPos := newSlotPos

                consumedDesc := True
                goto(poll)
              }
            } elsewhen (io.next_read_slot.valid) {
              // We don't have a read slot yet, but there is a free one, so allocate it.
              io.next_read_slot.ready := True

              // Pushing into the read queue might take a bit, but io.next_read_slot only fires one cycle.
              // Therefore, remember the slot, so we go down the haveReadSlot path next cycle.
              haveReadSlot := True
              readSlot := io.next_read_slot.payload
              readSlotPos := U(0)
              // Clearing here means we won't get blocked for the next read descriptor of this message,
              // since technically the slot is no longer free now so doPoll would mask out the queue otherwise
              blockedByReassembly(queueIdx) := False

              // Try to push into the queue in the first cycle.
              io.read_queue.valid := True
              io.read_queue.payload.slot := io.next_read_slot.payload
              io.read_queue.payload.pos := U(0)
              when (io.read_queue.ready) {
                readSlotPos := descriptor.length.resized

                consumedDesc := True
                goto(poll)
              }
            } otherwise {
              // We don't have a read slot yet, and there is no free one, so re-queue with needsReassembly set.
              blockedByReassembly(queueIdx) := True
              when (numWriteIovecs =/= U(0)) {
                io.err := U(18)
              }
              goto(poll)
            }
          }

          // Advance to next descriptor, if we succesfully consumed this one (instead of e.g. failing to allocate a read buffer)
          when (consumedDesc) {
            val nextQueuePtr = queuePtr + 1
            val wrapQueuePtr = Mux(nextQueuePtr === queueSize, U(0), nextQueuePtr)
            queuePtrs.write(queueIdx, Mux(nextQueuePtr === queueSize, U(0), nextQueuePtr))
            numDesc := numDesc + 1
            when (!descriptor.flag_next) {
              // No next descriptor -> we're done here.
              // Mark the slot as ready.
              slots(queueIdx)(slot).numWriteIovecs := newNumWriteIovecs
              slots(queueIdx)(slot).hasReadSlot := haveReadSlot
              slots(queueIdx)(slot).readSlot := readSlot
              slots(queueIdx)(slot).ready := True
              slots(queueIdx)(slot).numDesc := numDesc + 1
              slots(queueIdx)(slot).id := firstId
            }

            inChain := descriptor.flag_next
          }
        }
      }
    }
  }

  io.queue_complete.ready := io.complete_cmds.ready
  io.complete_cmds.valid := io.queue_complete.valid
  io.complete_cmds.payload.queue := io.queue_complete.payload
  val complete_slot = slots(io.queue_complete.payload)(readySlot(io.queue_complete.payload))
  io.complete_cmds.payload.numDesc := complete_slot.numDesc
  io.complete_cmds.payload.id := complete_slot.id
  io.complete_cmds.payload.length := U(0)
  when (io.complete_cmds.fire) {
    complete_slot.ready := False
  }
}
