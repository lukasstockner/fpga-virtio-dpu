package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class CompleteReq(s: Settings) extends Bundle {
  // Which queue the completion belongs to.
  val queue = UInt(s.queueBits)
  // How many descriptors this message used.
  val numDesc = UInt(16 bits)
  // How much data we wrote for this message.
  val length = UInt(32 bits)
  // The buffer ID of the message.
  val id = UInt(16 bits)
}

case class VirtioQueueCompleter(s: Settings) extends Component {
  val io = new Bundle {
    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    val cmds = slave Stream (CompleteReq(s))

    val msix_trigger = master Flow(MsiXTrigger(s))

    val queue_reset = slave Stream (UInt(s.queueBits))

    val queue_info_req = master Stream (UInt(s.queueBits))
    val queue_info_rsp = slave Flow (VirtioQueueInfo())
  }

  val wrapCounter = Reg(Bits(s.numQueues bits))
  wrapCounter.init(wrapCounter.getAllTrue)

  // Tracks which descriptor position we will mark as used next within each queue.
  val queuePtrs = Mem(UInt(16 bits), s.numQueues)
  queuePtrs.init((0 until s.numQueues).map(_ => U(0)))
  val queuePtrWrite = queuePtrs.writePort()
  queuePtrWrite.setIdle()

  io.req.setIdle()
  io.rsp.setBlocked()
  io.queue_info_req.setIdle()
  io.msix_trigger.setIdle()
  io.queue_reset.setBlocked()

  // Queue for completion requests.
  val cmds = StreamFifo(CompleteReq(s), 4)
  cmds.io.push << io.cmds
  cmds.io.pop.ready := False

  val fsm = new StateMachine {
    val entry = Reg(cmds.io.pop.payloadType)
    val queuePtrReadPos = CombInit(entry.queue)
    val queuePtr = queuePtrs.readSync(queuePtrReadPos)
    val queueInfo = Reg(VirtioQueueInfo())

    // Entry point state: Wait for an iovec in the queue.
    val idle = new State with EntryPoint {
      whenIsActive {
        cmds.io.pop.ready := io.queue_info_req.ready
        when(cmds.io.pop.fire) {
          entry := cmds.io.pop.payload
          queuePtrReadPos := cmds.io.pop.payload.queue // Ensure the read is ready next cycle
          io.queue_info_req.payload := cmds.io.pop.payload.queue
          io.queue_info_req.valid := True
          goto(sendHeader)
        }
        when (io.queue_reset.valid) {
          wrapCounter(io.queue_reset.payload) := True
          queuePtrWrite.valid := True
          queuePtrWrite.payload.address := io.queue_reset.payload
          queuePtrWrite.payload.data := U(0)
          io.queue_reset.ready := True
        }
      }
    }
    // Send the first fragment of the DMA write (contains the header).
    val queueInfoValid = Reg(Bool) init False clearWhen io.queue_info_req.fire setWhen io.queue_info_rsp.fire
    val sendHeader = new State {
      whenIsActive {
        val info = CombInit(queueInfo)
        when (io.queue_info_rsp.valid) {
          queueInfo := io.queue_info_rsp.payload
          info := io.queue_info_rsp.payload
        }

        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := info.desc(63 downto 2) + (queuePtr << 2)
        desc.dwordCount := U(4)
        desc.reqType := B"4'b0001"
        desc.poisoned := False
        desc.requesterFunc := info.func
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

        io.req.valid := queueInfoValid || io.queue_info_rsp.fire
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
          when(nextPtr >= queueInfo.size) {
            nextPtrWrap := nextPtr - queueInfo.size
            wrapCounter(entry.queue) := ~wrapCounter(entry.queue)
          }
          queuePtrWrite.valid := True
          queuePtrWrite.payload.address := entry.queue
          queuePtrWrite.payload.data := nextPtrWrap.resize(16 bits)
          // TODO: Check if device has suppressed notifications (not mandatory, would require a DMA read)
          io.msix_trigger.payload.func := queueInfo.func.resized
          io.msix_trigger.payload.vector := queueInfo.msix_vector.resized
          io.msix_trigger.valid := queueInfo.msix_vector =/= U"16'xffff"
          goto(idle)
        }
      }
    }
  }
}
