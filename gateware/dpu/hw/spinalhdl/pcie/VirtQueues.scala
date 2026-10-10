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
    U(2) -> (io.b.ready),
    U(3) -> (io.c.ready),
    default -> False,
  )
  io.a.valid := io.joined.valid & (tag === U(1))
  io.b.valid := io.joined.valid & (tag === U(2))
  io.c.valid := io.joined.valid & (tag === U(3))
  io.a.payload := io.joined.payload
  io.b.payload := io.joined.payload
  io.c.payload := io.joined.payload
}

case class MessageReadReq(queueBits: BitCount, reassemblyPosBits: BitCount) extends Bundle {
  // Which queue to read from
  val queue = UInt(queueBits)
  // The first 128b chunk to read
  val pos = UInt(reassemblyPosBits - (4 bits))
  // The last 128b chunks to read (inclusive)
  val end = UInt(reassemblyPosBits - (4 bits))
}

case class VirtioQueueHandler(queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
  val reassemblyPosBits = BigInt(reassemblyBytes).bitLength bits
  val numQueues = 1 << queueBits.value
  val io = new Bundle {
    val queue_info = master(QueueQueryChannel(queueBits, VirtioQueueInfo()))
    val queue_desc = master(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_enable = in Bits(numQueues bits)

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(queueBits))

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(numQueues bits)
    val queue_complete = slave Stream (UInt(queueBits))

    val message_read_req = slave Stream (MessageReadReq(queueBits, reassemblyPosBits))
    val message_read_rsp = master Stream (Fragment(Bits(128 bits)))

    val pollerErr = out port UInt(8 bits)
    val readerErr = out port UInt(8 bits)
  }

  val queue_info_multiplexer = QueueQueryMultiplex(queueBits, VirtioQueueInfo())
  queue_info_multiplexer.io.joined <> io.queue_info

  // FSM for polling queues, reading descriptors and filling read/write iovec buffers.
  val poller = VirtioQueuePoller(queueBits, reassemblyBytes, descPerMessage)
  poller.io.err <> io.pollerErr
  poller.io.queue_info <> queue_info_multiplexer.io.a
  poller.io.queue_enable <> io.queue_enable
  poller.io.queue_kick << io.queue_kick
  poller.io.queue_ready <> io.queue_ready
  poller.io.queue_complete << io.queue_complete

  // FSM for performing DMA reads to load the data in readable iovecs.
  val reader = VirtioQueueReader(poller.readTagType, reassemblyBytes)
  reader.io.fetch_req << poller.io.fetch_req
  reader.io.fetch_rsp >> poller.io.fetch_rsp
  reader.io.next_slot >> poller.io.next_read_slot
  reader.io.free_cmds << poller.io.read_free_cmds
  reader.io.err <> io.readerErr

  // Hook up message read channel
  poller.io.slot_lookup_req := io.message_read_req.payload.queue
  val message_read = BufferReadReq(reassemblyPosBits)
  message_read.pos := io.message_read_req.payload.pos
  message_read.end := io.message_read_req.payload.end
  message_read.slot := poller.io.slot_lookup_rsp
  io.message_read_req.translateWith(message_read) >> reader.io.read_req
  io.message_read_rsp << reader.io.read_rsp

  // FSM for marking descriptors as used.
  val completer = VirtioQueueCompleter(queueBits)
  completer.io.cmds << poller.io.complete_cmds
  completer.io.queue_info <> queue_info_multiplexer.io.b

  // Multiplex poll and reader requests. Poll has priority, then completer, finally reader.
  StreamArbiterFactory.lowerFirst.noLock.onArgs(poller.io.req, completer.io.req, reader.io.req) >> io.req

  // Demultiplex responses by tag.
  val demux = DemultiplexTLP()
  demux.io.a >> poller.io.rsp
  demux.io.b >> reader.io.rsp
  demux.io.c >> completer.io.rsp
  demux.io.joined << io.rsp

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

}
