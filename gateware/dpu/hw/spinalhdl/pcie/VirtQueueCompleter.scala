package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class CompleteReq(queueBits: BitCount) extends Bundle {
  // Which queue the completion belongs to.
  val queue = UInt(queueBits)
  // How many descriptors this message used.
  val numDesc = UInt(16 bits)
  // How much data we wrote for this message.
  val length = UInt(32 bits)
  // The buffer ID of the message.
  val id = UInt(16 bits)
}

case class VirtioQueueCompleter(queueBits: BitCount) extends Component {
  val numQueues = 1 << queueBits.value
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    val cmds = slave Stream (CompleteReq(queueBits))

    val msix_trigger = master Flow(UInt(2 bits))

    val queue_info = master(QueueQueryChannel(queueBits, VirtioQueueInfo()))
  }

  val wrapCounter = Reg(Bits(numQueues bits))
  wrapCounter.init(wrapCounter.getAllTrue)

  // Tracks which descriptor position we will mark as used next within each queue.
  val queuePtrs = Mem(UInt(16 bits), numQueues)
  queuePtrs.init((0 until numQueues).map(_ => U(0)))

  io.req.setIdle()
  io.rsp.setBlocked()
  io.queue_info.setIdle()
  io.msix_trigger.setIdle()

  // Queue for completion requests.
  val cmds = StreamFifo(CompleteReq(queueBits), 4)
  cmds.io.push << io.cmds
  cmds.io.pop.ready := False

  val fsm = new StateMachine {
    val entry = Reg(cmds.io.pop.payloadType)
    val queuePtrReadPos = CombInit(entry.queue)
    val queuePtr = queuePtrs.readSync(queuePtrReadPos)
    val queueSize = Reg(UInt(16 bits))
    val queueMsixVector = Reg(UInt(16 bits))

    // Entry point state: Wait for an iovec in the queue.
    val idle = new State with EntryPoint {
      whenIsActive {
        cmds.io.pop.ready := True
        when(cmds.io.pop.fire) {
          entry := cmds.io.pop.payload
          queuePtrReadPos := cmds.io.pop.payload.queue // Ensure the read is ready next cycle
          io.queue_info.queue := cmds.io.pop.payload.queue
          io.queue_info.valid := True
          goto(sendHeader)
        }
      }
    }
    // Send the first fragment of the DMA write (contains the header).
    val sendHeader = new State {
      whenIsActive {
        // Read the queue info.
        // Only set the TLP fragment as valid once it is ready.
        // Ideally, this should immediately be the case as we already start the request in the idle state.
        io.queue_info.queue := entry.queue
        io.queue_info.valid := True

        queueSize := io.queue_info.data.size
        queueMsixVector := io.queue_info.data.msix_vector

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := io.queue_info.data.desc(63 downto 2) + (queuePtr << 2)
        desc.dwordCount := U(4)
        desc.reqType := B"4'b0001"
        desc.poisoned := False
        desc.requesterFunc := U(0)
        desc.requesterBus := U(0)
        desc.requesterIdEnable := False
        desc.tag := U(3)
        desc.completerFunc := U(0)
        desc.completerBus := U(0)
        desc.tc := B(0)
        desc.attrs.noSnoop := False
        desc.attrs.idBasedOrdering := False
        // PCIe maintains ordering between writes unless RO is set on the *later* write.
        // Here, we must ensure the ordering of "data writes, THEN descriptor write, THEN interrupt".
        // Therefore, the data writes may have RO set (as virtio considers the iovec to be device-owned until
        // it's marked as complete, so the host must not assume any ordering of writes to it), but
        // the descriptor and MSI-X write must NOT have RO set so they're guaranteed to land second-to-last
        // and last, respectively.
        desc.attrs.relaxedOrdering := False
        desc.forceECRC := False

        io.req.valid := io.queue_info.ready
        io.req.payload.last := False
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        io.req.payload.fragment.user.first_be := B"4'b1111"
        io.req.payload.fragment.user.last_be := B"4'b1111"

        when(io.req.fire) {
          goto(sendData)
        }
      }
    }
    // Send the second fragment of the DMA write (contains the descriptor).
    val sendData: State = new State {
      whenIsActive {
        val desc = PackedDescriptor()
        desc.addr := U(0)
        desc.length := entry.length
        desc.id := entry.id
        desc.flag_next := False
        desc.flag_write := entry.length =/= U(0)
        desc.flag_indirect := False
        desc.reserved1 := B(0)
        desc.reserved2 := B(0)

        desc.flag_avail := wrapCounter(entry.queue)
        desc.flag_used := wrapCounter(entry.queue)

        io.req.valid := True
        io.req.payload.last := True
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        io.req.payload.fragment.user.first_be := B"4'b1111"
        io.req.payload.fragment.user.last_be := B"4'b1111"

        when(io.req.fire) {
          val nextPtr = queuePtr +^ entry.numDesc
          val nextPtrWrap = CombInit(nextPtr)
          when(nextPtr >= queueSize) {
            nextPtrWrap := nextPtr - queueSize
            wrapCounter(entry.queue) := ~wrapCounter(entry.queue)
          }
          queuePtrs.write(
            entry.queue,
            nextPtrWrap.resize(16 bits),
            ConditionalContext.isTrue()
          )
          when (queueMsixVector === U"16'xffff") {
            goto(idle)
          } otherwise {
            // TODO: Check if device has suppressed notifications (not mandatory, would require a DMA read)
            io.msix_trigger.payload := queueMsixVector.resized
            io.msix_trigger.valid := True
            goto(idle)
          }
        }
      }
    }
  }
}
