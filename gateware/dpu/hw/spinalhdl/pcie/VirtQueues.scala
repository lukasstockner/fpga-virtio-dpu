package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class PackedDescriptor() extends Bundle {
  val addr = UInt(64 bits)
  val length = UInt(32 bits)
  val id = UInt(16 bits)
  val flag_next = Bool()
  val flag_write = Bool()
  val flag_indirect = Bool()
  val reserved1 = Bits(4 bits)
  val flag_avail = Bool()
  val reserved2 = Bits(7 bits)
  val flag_used = Bool()
}

// TODO: Generalize
case class DemultiplexTLP() extends Component {
  val io = new Bundle {
    val joined = slave Stream (Fragment(TLP(TLP_RC_User())))
    val a = master Stream (Fragment(TLP(TLP_RC_User())))
    val b = master Stream (Fragment(TLP(TLP_RC_User())))
    val c = master Stream (Fragment(TLP(TLP_RC_User())))
    val d = master Stream (Fragment(TLP(TLP_RC_User())))
  }

  val active = Reg(Bool) init False
  val tagReg = Reg(UInt(8 bits))
  val tag = CombInit(tagReg)
  when (active && io.joined.lastFire) {
    active := False
  }
  when (io.joined.isFirst) {
    active := !io.joined.isLast
    val desc = PcieRCDescriptor()
    desc.assignFromBits(io.joined.payload.fragment.data(95 downto 0))
    tagReg := desc.tag
    tag := desc.tag
  }
  io.joined.ready := tag.mux(
    U(1) -> (io.a.ready),
    //U(2) -> (io.b.ready),
    U(3) -> (io.c.ready),
    U(4) -> (io.d.ready),
    default -> io.b.ready,
  )
  io.a.valid := io.joined.valid & (tag === U(1))
  io.b.valid := io.joined.valid & (tag(4))
  io.c.valid := io.joined.valid & (tag === U(3))
  // Tag 4 is used by MSI-X
  io.d.valid := io.joined.valid & (tag === U(5))
  io.a.payload := io.joined.payload
  io.b.payload := io.joined.payload
  io.c.payload := io.joined.payload
  io.d.payload := io.joined.payload
}

case class MessageCompleteReq(s: Settings) extends Bundle {
  // Which queue the completion belongs to.
  val queue = UInt(s.queueBits)
  // How many descriptors this message used.
  val numDesc = UInt(16 bits)
  // How much data we wrote for this message.
  val length = UInt(32 bits)
  // The buffer ID of the message.
  val id = UInt(16 bits)
  // Slot index for the VirtioQueuePoller and VirtioQueueWriter
  val messageSlot = UInt(s.messageSlotBits)
  // Whether this message has a read slot
  val hasReadSlot = Bool()
  // Slot index for the VirtioQueueReader
  val readSlot = UInt(s.readSlotBits)

  def toCompleter() : CompleteReq = {
    val req = CompleteReq(s)
    req.queue := this.queue
    req.numDesc := this.numDesc
    req.length := this.length
    req.id := this.id
    req
  }

  def toPoller() : PollSlotFreeReq = {
    val req = PollSlotFreeReq(s)
    req.queue := this.queue
    req.slot := this.messageSlot
    req
  }

  def toReader() : UInt = {
    CombInit(this.readSlot)
  }
}

case class VirtioQueues(s: Settings) extends Component {
  val io = new Bundle {
    val queue_info_req = master Stream (UInt(s.queueBits))
    val queue_info_rsp = slave Flow (VirtioQueueInfo())

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // RQs issued by the MSI-X block.
    val msix_req = slave Stream (Fragment(TLP(TLP_RQ_User())))
    val msix_trigger = master Flow(MsiXTrigger(s))

    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(s.queueBits))
    val queue_reset = slave Stream (UInt(s.queueBits))

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(s.numQueues bits)
    val queue_complete = slave Stream (MessageCompleteReq(s))

    // Channel to read message data
    val message_read_req = slave Stream (MessageReadReq(s))
    val message_read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val message_write = slave Stream(Fragment(MessageWriteReq(s)))

    // Channel to resolve queue numbers to message info
    val info_req = slave Flow(UInt(s.queueBits))
    val info_rsp = master Stream(MessageInfo(s))

    val pollerErr = out port UInt(8 bits)
    val readerErr = out port UInt(8 bits)
  }

  // FSM for polling queues, reading descriptors and filling read/write iovec buffers.
  val poller = VirtioQueuePoller(s)
  poller.io.err <> io.pollerErr
  poller.io.queue_kick << io.queue_kick
  poller.io.queue_ready <> io.queue_ready
  poller.io.free_cmds << io.queue_complete.toFlowFire.map(_.toPoller())
  poller.io.info_req << io.info_req
  poller.io.info_rsp >> io.info_rsp

  // FSM for performing DMA reads to load the data in readable iovecs.
  val reader = VirtioQueueReader(poller.readTagType, s)
  reader.io.fetch_req << poller.io.fetch_req
  reader.io.fetch_rsp >> poller.io.fetch_rsp
  reader.io.next_slot >> poller.io.next_read_slot
  reader.io.err <> io.readerErr
  reader.io.read_req << io.message_read_req
  reader.io.read_rsp >> io.message_read_rsp
  val reader_free_cmds = io.queue_complete.toFlowFire.takeWhen(io.queue_complete.payload.hasReadSlot).map(_.toReader())
  when (reader_free_cmds.valid) {
    reader.io.free_cmds.valid := True
    reader.io.free_cmds.payload := reader_free_cmds.payload
    poller.io.read_free_cmds.ready := False
  } otherwise {
    reader.io.free_cmds.valid := poller.io.read_free_cmds.valid
    reader.io.free_cmds.payload := poller.io.read_free_cmds.payload
    poller.io.read_free_cmds.ready := True
  }

  // FSM for performing DMA writes.
  val writer = VirtioQueueWriter(s)
  writer.io.write << io.message_write
  writer.io.iovecs << poller.io.write_iovecs

  // FSM for marking descriptors as used.
  val completer = VirtioQueueCompleter(s)
  completer.io.cmds << io.queue_complete.map(_.toCompleter())
  completer.io.msix_trigger >> io.msix_trigger

  // Multiplex queue info requests
  val queue_info_multiplexer = QueueQueryMultiplex(UInt(s.queueBits), VirtioQueueInfo(), 2)
  queue_info_multiplexer.io.req >> io.queue_info_req
  queue_info_multiplexer.io.rsp << io.queue_info_rsp
  queue_info_multiplexer.connect(List((poller.io.queue_info_req, poller.io.queue_info_rsp), (completer.io.queue_info_req, completer.io.queue_info_rsp)))

  // Multiplex RQ TLPs in priority order.
  StreamArbiterFactory.lowerFirst.fragmentLock.onArgs(io.msix_req, poller.io.req, completer.io.req, reader.io.req, writer.io.req) >> io.req

  // Demultiplex responses by tag.
  val demux = DemultiplexTLP()
  demux.io.a >> poller.io.rsp
  demux.io.b >> reader.io.rsp
  demux.io.c >> completer.io.rsp
  demux.io.d >> writer.io.rsp
  demux.io.joined << io.rsp

  // Reset FSM
  val reset_fsm = new StateMachine {
    io.queue_reset.setBlocked()
    poller.io.queue_reset.setIdle()
    poller.io.queue_reset.payload := io.queue_reset.payload
    completer.io.queue_reset.setIdle()
    completer.io.queue_reset.payload := io.queue_reset.payload
    val resetPoller: State = new State with EntryPoint {
      whenIsActive {
        when (io.queue_reset.valid) {
          poller.io.queue_reset.valid := True
          when (poller.io.queue_reset.fire) {
            goto(resetCompleter)
          }
        }
      }
    }
    val resetCompleter = new State {
      whenIsActive {
        completer.io.queue_reset.valid := True
        when (completer.io.queue_reset.fire) {
          io.queue_reset.ready := True
          goto(resetPoller)
        }
      }
    }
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
   * Once it has response data ready, it can stream it into the VirtioQueues, which will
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

}
