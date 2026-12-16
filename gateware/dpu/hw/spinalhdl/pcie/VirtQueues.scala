package spinalhdl.pcie

import spinalhdl._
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

case class DemultiplexTLP() extends Component {
  val io = new Bundle {
    val joined = slave Stream (Fragment(TLP(TLP_RC_User())))
    val poller = master Stream (Fragment(TLP(TLP_RC_User())))
    val reader = master Stream (Fragment(TLP(TLP_RC_User())))
  }

  // Remember transaction tag for the entire TLP
  val tagReg = Reg(UInt(8 bits))
  val tag = CombInit(tagReg)
  when (io.joined.isFirst) {
    val desc = PcieRCDescriptor()
    desc.assignFromBits(io.joined.payload.fragment.data(95 downto 0))
    tagReg := desc.tag
    tag := desc.tag
  }

  // Tag 1 is used by the poller
  val isPoller = tag === U(1)
  // Tag 2 is unused
  // Tag 3 is used by the completer
  // Tag 4 is used by MSI-X
  // Tag 5 is used by the writer
  // Tag 16-31 are used by the reader
  val isReader = tag(4)

  val active = List(tag === U(1), tag(4))
  val demuxed = StreamDemuxOh(io.joined, List(isPoller, isReader))
  io.poller << demuxed(0)
  io.reader << demuxed(1)
}

case class MessageCompleteCmd(s: Settings) extends Bundle {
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

  def toCompleter() : CompleteCmd = {
    val req = CompleteCmd(s)
    req.queue := this.queue
    req.numDesc := this.numDesc
    req.length := this.length
    req.id := this.id
    req
  }

  def toPoller() : UInt = {
    CombInit(this.queue)
  }

  def toReader() : UInt = {
    CombInit(this.readSlot)
  }
}

case class VirtioQueues(s: Settings) extends Component {
  val io = new Bundle {
    // PCIe TLP channels
    val tlp_rq = master Stream (Fragment(TLP(TLP_RQ_User())))
    val tlp_rc = slave Stream (Fragment(TLP(TLP_RC_User())))

    val pollerErr = out port UInt(8 bits)
    val readerErr = out port UInt(8 bits)

    ///// Interface to config block /////

    // Channel to get the info of the given queue
    val queue_info_req = master Stream (UInt(s.queueBits))
    val queue_info_rsp = slave Stream (VirtioQueueInfo())

    // RQs issued by the MSI-X block.
    val msix_tlp_rq = slave Stream (Fragment(TLP(TLP_RQ_User())))
    // Channel to trigger an MSI-X interrupt.
    val msix_trigger = master Flow(MsiXTrigger(s))

    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(s.queueBits))
    val queue_reset = slave Stream (UInt(s.queueBits))

    ///// Interface to Device implementation /////

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(s.numQueues bits)

    // Channel to get the next message on the given queue
    val message_req = slave Stream(UInt(s.queueBits))
    val message_rsp = master Stream(MessageInfo(s))

    // Channel to read message data
    val read_req = slave Stream (MessageReadReq(s))
    val read_rsp = master Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val write_cmd = slave Stream(Fragment(MessageWriteCmd(s)))

    // Channel to mark messages as complete
    val complete_cmd = slave Stream (MessageCompleteCmd(s))
  }

  // FSM for polling queues, reading descriptors and filling read/write iovec buffers.
  val poller = VirtioQueuePoller(s)
  poller.io.err <> io.pollerErr
  poller.io.queue_kick << io.queue_kick
  poller.io.queue_ready <> io.queue_ready
  poller.io.complete_cmd << io.complete_cmd.toFlowFire.map(_.toPoller())
  poller.io.message_req << io.message_req
  poller.io.message_rsp >> io.message_rsp

  // FSM for performing DMA reads to load the data in readable iovecs.
  val reader = VirtioQueueReader(poller.readTagType, s)
  reader.io.fetch_req << poller.io.fetch_req
  reader.io.fetch_rsp >> poller.io.fetch_rsp
  reader.io.next_slot >> poller.io.reader_next_slot
  reader.io.err <> io.readerErr
  reader.io.read_req << io.read_req
  reader.io.read_rsp >> io.read_rsp
  val reader_free_cmd = io.complete_cmd.toFlowFire.takeWhen(io.complete_cmd.payload.hasReadSlot).map(_.toReader())
  when (reader_free_cmd.valid) {
    reader.io.free_cmd.valid := True
    reader.io.free_cmd.payload := reader_free_cmd.payload
    poller.io.reader_free_cmd.ready := False
  } otherwise {
    reader.io.free_cmd.valid := poller.io.reader_free_cmd.valid
    reader.io.free_cmd.payload := poller.io.reader_free_cmd.payload
    poller.io.reader_free_cmd.ready := True
  }

  // FSM for performing DMA writes.
  val writer = VirtioQueueWriter(s)
  writer.io.write_cmd << io.write_cmd
  writer.io.iovec_cmd << poller.io.writer_iovec_cmd

  // FSM for marking descriptors as used.
  val completer = VirtioQueueCompleter(s)
  completer.io.cmd << io.complete_cmd.map(_.toCompleter())
  completer.io.msix_trigger >> io.msix_trigger

  // Multiplex queue info requests
  val queue_info_multiplexer = ReqRspMultiplex(UInt(s.queueBits), VirtioQueueInfo(), 2)
  queue_info_multiplexer.io.req >> io.queue_info_req
  queue_info_multiplexer.io.rsp << io.queue_info_rsp
  queue_info_multiplexer.connect(List((poller.io.queue_info_req, poller.io.queue_info_rsp), (completer.io.queue_info_req, completer.io.queue_info_rsp)))

  // Multiplex RQ TLPs in priority order.
  StreamArbiterFactory.lowerFirst.fragmentLock.onArgs(io.msix_tlp_rq, poller.io.tlp_rq, completer.io.tlp_rq, reader.io.tlp_rq, writer.io.tlp_rq) >> io.tlp_rq

  // Demultiplex responses by tag.
  val demux = DemultiplexTLP()
  demux.io.poller >> poller.io.tlp_rc
  demux.io.reader >> reader.io.tlp_rc
  demux.io.joined << io.tlp_rc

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
