package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

// TODO: Generalize
case class DemultiplexTLP() extends Component {
  val io = new Bundle {
    val joined = slave Stream (Fragment(TLP(TLP_RC_User())))
    val a = master Stream (Fragment(TLP(TLP_RC_User())))
    val b = master Stream (Fragment(TLP(TLP_RC_User())))
  }

  val active = Reg(Bool) init False
  val toAReg = Reg(Bool)
  val toA = Bool()
  toA := toAReg
  when (active && io.joined.lastFire) {
    active := False
  }
  when (io.joined.isFirst) {
    active := !io.joined.isLast
    val desc = PcieRCDescriptor()
    desc.assignFromBits(io.joined.payload.fragment.data(95 downto 0))
    toA := desc.tag === U(1)
    toAReg := toA
    io.joined.ready := Mux(toA, io.a.ready, io.b.ready)
    io.a.valid := io.joined.valid & (toA === True)
    io.b.valid := io.joined.valid & (toA === False)
  } otherwise {
    io.joined.ready := active & Mux(toA, io.a.ready, io.b.ready)
    io.a.valid := io.joined.valid & active & (toA === True)
    io.b.valid := io.joined.valid & active & (toA === False)
  }
  io.a.payload := io.joined.payload
  io.b.payload := io.joined.payload
}

case class VirtioQueueHandler(queueBits: BitCount, reassemblyBytes: Int, descPerMessage: Int) extends Component {
  val numQueues = 1 << queueBits.value
  val io = new Bundle {
    val queue_size = master(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_desc = master(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_enable = in Bits(numQueues bits)

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
    val rsp = slave Stream (Fragment(TLP(TLP_RC_User())))

    // Signal to process the VQ with the given ID
    val queue_kick = slave Flow(UInt(queueBits))

    // Indication that a VQ has a message ready for processing
    val queue_ready = out Bits(numQueues bits)

    val pollerErr = out port UInt(8 bits)
    val readerErr = out port UInt(8 bits)
  }

  // FSM for polling queues, reading descriptors and filling read/write iovec buffers.
  val poller = VirtioQueuePoller(queueBits, reassemblyBytes, descPerMessage)
  poller.io.err <> io.pollerErr
  poller.io.queue_desc <> io.queue_desc
  poller.io.queue_size <> io.queue_size
  poller.io.queue_enable <> io.queue_enable
  poller.io.queue_kick << io.queue_kick

  // FSM for performing DMA reads to load the data in readable iovecs.
  val reader = VirtioQueueReader(reassemblyBytes)
  reader.io.queue << poller.io.read_queue
  reader.io.next_slot >> poller.io.next_read_slot
  reader.io.err <> io.readerErr

  // Multiplex poll and reader requests. Poll has priority.
  StreamArbiterFactory.lowerFirst.noLock.onArgs(poller.io.req, reader.io.req) >> io.req

  // Demultiplex responses by tag.
  val demux = DemultiplexTLP()
  demux.io.a >> poller.io.rsp
  demux.io.b >> reader.io.rsp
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
