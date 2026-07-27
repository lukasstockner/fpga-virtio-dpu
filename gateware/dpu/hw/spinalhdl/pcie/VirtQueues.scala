package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class VirtioQueueHandler(queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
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
  }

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

  io.req.valid := False
  io.req.payload.last := False
  io.req.payload.fragment.data := B(0)
  io.req.payload.fragment.keep_dw := B(0)
  io.req.payload.fragment.user.assignFromBits(B"62'b0")

  io.rsp.ready := False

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
   * issue DMA writes to thewrite-type iovecs. Once the response is done, we write a used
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
  // Has space for two full messages (one being read, one being processed)
  val reassemblyMem = Mem(Bits(128 bits), 2 * ((reassemblyBytes + 15)/16))
  // 0 = free, 1 = being filled, 2 = valid, 3 = being processed
  val reassemblyMemState = Vec.fill(2)(Reg(UInt(2 bits)) init U(0))
  val reassemblyMemFree = reassemblyMemState.map(_ === U(0)).orR

  // Tracks whether the given VQ is known to need a reassembly memory.
  val needsReassembly = Reg(Bits(numQueues bits)) init B(0)

  // Holds available write iovecs.
  // Has space for two full messages per queue (one being fetched, one being written).
  val writeDescriptorAddrLo = Mem(UInt(32 bits), 2 * descPerMessage)
  val writeDescriptorAddrHi = Mem(UInt(32 bits), 2 * descPerMessage)
  val writeDescriptorLength = Mem(UInt(32 bits), 2 * descPerMessage)
  // 0 = free, 1 = being filled, 2 = valid, 3 = being processed
  val writeDescriptorState = Vec.fill(numQueues)(Vec.fill(2)(Reg(UInt(2 bits)) init U(0)))
  val writeDescriptorFree = writeDescriptorState.map(_.map(_ === U(0)).orR).asBits

  // Tracks which descriptor to poll next.
  val queuePtrs = Mem(UInt(32 bits), numQueues)
  queuePtrs.init((0 until numQueues).map(_ => U(0)))

  // Whether VQs should be polled depends on:
  // - Whether the queue is even enabled
  // - Whether we got a kick for the VQ
  // - Whether we have space for write descriptors
  // - Whetver we need a reassembly buffer and, if yes, whether one is available
  val doPoll = io.queue_enable & needsPoll & writeDescriptorFree & (~needsReassembly | reassemblyMemFree.asBits.resized)

  val poller = new StateMachine {
    val pollIndex = Reg(UInt(queueBits))
    val pollAddr = Reg(UInt(64 bits))
    val pollData = Reg(Bits(128 bits))
    val pollDataDWs = Reg(UInt(2 bits))
    val queuePtr = queuePtrs.readSync(pollIndex)
    val idle = new State with EntryPoint {
      whenIsActive {
        when (doPoll.orR) {
          val index = OHToUInt(OHMasking.first(doPoll))
          pollIndex := index

          io.queue_desc.valid := True
          io.queue_desc.queue := index
          when (io.queue_desc.ready) {
            pollAddr := io.queue_desc.data
            goto(sendRead)
          }
        }
      }
    }
    val sendRead = new State {
      whenIsActive {
        // TODO: Ensure pollAddr alignment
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
        desc.attrs.relaxedOrdering := False
        desc.forceECRC := False

        io.req.valid := True
        io.req.payload.last := True
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        io.req.payload.fragment.user.first_be := B"4'b1111"
        io.req.payload.fragment.user.last_be := B"4'b1111"

        when (io.req.fire) {
          pollDataDWs := U(0)
          goto(recvReadStart)
        }
      }
    }
    val recvReadStart: State = new State {
      whenIsActive {
        io.rsp.ready := True
        when (io.rsp.fire) {
          val desc = PcieRCDescriptor()
          desc.assignFromBits(io.rsp.payload.fragment.data(95 downto 0))
          // TODO: Ensure lowerAddr correct
          // TODO: Ensure error code zero
          // TODO: Check RequestCompleted
          // TODO: Check completion status
          // TODO: Check tag
          // TODO: Check poisoning
          // TODO: Check firstBE
          // TODO: Check lastBE
          // TODO: Check keep
          // TODO: Check dword count

          // The DW after the descriptor is guaranteed to be valid.
          pollData.subdivideIn(32 bits)(pollDataDWs) := io.rsp.payload.fragment.data(127 downto 96)
          pollDataDWs := pollDataDWs + 1

          // Stay in this state if there is no more payload for this TLP
          when (!io.rsp.payload.last) {
            goto(recvReadContinue)
          }
        }
      }
    }
    val recvReadContinue = new State {
      whenIsActive {
        io.rsp.ready := True
        when (io.rsp.fire) {
          for (i <- 0 to 2) {
            when (io.rsp.payload.fragment.keep_dw(i)) {
              pollData.subdivideIn(32 bits)(pollDataDWs + i) := io.rsp.payload.fragment.data.subdivideIn(32 bits)(i)
            }
          }
          // To get here, we must have had one DW in the initial beat,
          // and we only read 4 total, so if we get 3 in the second beat, we're done.
          when (io.rsp.payload.fragment.keep_dw(2 downto 0) === B"3'b111") {
            goto(handle)
          } otherwise {
            pollDataDWs := pollDataDWs + CountOne(io.rsp.payload.fragment.keep_dw(2 downto 0))
            // TODO: This should always be the case
            when (io.rsp.last) {
              goto(recvReadStart)
            }
          }
        }
      }
    }
    val handle = new State {
      whenIsActive {
        val flagNext = pollData(112)
        val flagWrite = pollData(113)
        val flagIndirect = pollData(113)
        val flagAvail = pollData(119)
        val flagUsed = pollData(127)

        io.queue_size.valid := True
        io.queue_size.queue := pollIndex
        when (io.queue_size.ready) {
          when (flagAvail === flagUsed) {
            // Descriptor is not available.
            // TODO: Ensure this doesn't happen in the middle of a chain.
            needsPoll(pollIndex) := False
            goto(idle)
          } otherwise {
            // READ-type and have reassembly mem: Push read task
            // READ-type and a reassembly mem is free: Reserve and push read task
            // READ-type and no reassembly mem is free: Mark needsReassembly, go back to idle
            // - Figure out exactly when to unset needsReassembly
            // WRITE-type: Allocate write iovec if we don't have one yet (must be available here) and push into it

            // TODO: Do something with the descriptor!

            // Advance to next descriptor
            val nextQueuePtr = queuePtr + 1
            queuePtrs.write(pollIndex, Mux(nextQueuePtr === io.queue_size.data, U(0), nextQueuePtr))
            when (!flagNext) {
              // No next descriptor -> we're done here.
              // TODO: Mark reassembly and write descriptor memory as ready!
            }
            goto(idle)
          }
        }
      }
    }
  }
}
