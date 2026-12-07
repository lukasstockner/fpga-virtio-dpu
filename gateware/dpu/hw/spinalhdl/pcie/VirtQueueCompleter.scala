package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class CompleteCmd(s: Settings) extends Bundle {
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
    val tlp_rq = master Stream (Fragment(TLP(TLP_RQ_User())))

    val cmd = slave Stream (CompleteCmd(s))

    val msix_trigger = master Flow(MsiXTrigger(s))

    val queue_reset = slave Stream (UInt(s.queueBits))

    val queue_info_req = master Stream (UInt(s.queueBits))
    val queue_info_rsp = slave Stream (VirtioQueueInfo())
  }

  val wrapCounter = Reg(Bits(s.numQueues bits))
  wrapCounter.init(wrapCounter.getAllTrue)

  // Tracks which descriptor position we will mark as used next within each queue.
  val queuePtrs = Mem(UInt(16 bits), s.numQueues)
  queuePtrs.init((0 until s.numQueues).map(_ => U(0)))
  val queuePtrWrite = queuePtrs.writePort()
  queuePtrWrite.setIdle()

  io.tlp_rq.setIdle()
  io.queue_info_req.setIdle()
  io.queue_info_rsp.setBlocked()
  io.msix_trigger.setIdle()
  io.queue_reset.setBlocked()

  // Queue for completion requests.
  val commands = StreamFifo(CompleteCmd(s), 4)
  commands.io.push << io.cmd
  commands.io.pop.ready := False

  val fsm = new StateMachine {
    val command = commands.io.pop.payload
    val queuePtr = queuePtrs.readSync(command.queue)

    // Receive queue info
    val infoValidReg = Reg(Bool) init False clearWhen io.queue_info_req.fire setWhen io.queue_info_rsp.fire
    val infoValid = infoValidReg || io.queue_info_rsp.fire
    val infoReg = Reg(VirtioQueueInfo())
    val info = CombInit(infoReg)
    when (io.queue_info_rsp.fire) {
      infoReg := io.queue_info_rsp.payload
      info := io.queue_info_rsp.payload
    }

    // Entry point state: Wait for an iovec in the queue.
    val idle = new State with EntryPoint {
      whenIsActive {
        when(commands.io.pop.valid) {
          io.queue_info_req.payload := command.queue
          io.queue_info_req.valid := True
          when (io.queue_info_req.fire) {
            goto(sendHeader)
          }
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
    val sendHeader = new State {
      whenIsActive {
        io.queue_info_rsp.ready := !infoValidReg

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

        io.tlp_rq.valid := infoValid || io.queue_info_rsp.fire
        io.tlp_rq.payload.last := False
        io.tlp_rq.payload.fragment.data := desc.asBits
        io.tlp_rq.payload.fragment.keep_dw := B"4'b1111"
        io.tlp_rq.payload.fragment.user.first_be := B"4'b1111"
        io.tlp_rq.payload.fragment.user.last_be := B"4'b1111"

        when(io.tlp_rq.fire) {
          goto(sendData)
        }
      }
    }
    // Send the second fragment of the DMA write (contains the descriptor).
    val sendData: State = new State {
      onExit {
        // Pop command
        commands.io.pop.ready := True
      }
      whenIsActive {
        val desc = PackedDescriptor()
        desc.addr := U(0)
        desc.length := command.length
        desc.id := command.id
        desc.flag_next := False
        desc.flag_write := command.length =/= U(0)
        desc.flag_indirect := False
        desc.reserved1 := B(0)
        desc.reserved2 := B(0)

        desc.flag_avail := wrapCounter(command.queue)
        desc.flag_used := wrapCounter(command.queue)

        io.tlp_rq.valid := True
        io.tlp_rq.payload.last := True
        io.tlp_rq.payload.fragment.data := desc.asBits
        io.tlp_rq.payload.fragment.keep_dw := B"4'b1111"
        io.tlp_rq.payload.fragment.user.first_be := B"4'b1111"
        io.tlp_rq.payload.fragment.user.last_be := B"4'b1111"

        when(io.tlp_rq.fire) {
          val nextPtr = queuePtr +^ command.numDesc
          val nextPtrWrap = CombInit(nextPtr)
          when(nextPtr >= info.size) {
            nextPtrWrap := nextPtr - info.size
            wrapCounter(command.queue) := ~wrapCounter(command.queue)
          }
          queuePtrWrite.valid := True
          queuePtrWrite.payload.address := command.queue
          queuePtrWrite.payload.data := nextPtrWrap.resize(16 bits)
          // TODO: Check if device has suppressed notifications (not mandatory, would require a DMA read)
          io.msix_trigger.payload.func := info.func.resized
          io.msix_trigger.payload.vector := info.msix_vector.resized
          io.msix_trigger.valid := info.msix_vector =/= U"16'xffff"
          goto(idle)
        }
      }
    }
  }
}
