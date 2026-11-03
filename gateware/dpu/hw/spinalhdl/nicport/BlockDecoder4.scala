package spinalhdl.nicport
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class DecoderState4() extends Bundle {
  // Whether we started in the middle of a packet.
  val startedInPacket = Bool()

  // Whether we're in the middle of a packet.
  val inPacket = Bool()

  // Mark the currently ongoing packet as done.
  val terminate = Bool()
  // The index of the last block of the ongoing packet.
  val terminateLastBlockPos = UInt(2 bits)
  // How many bytes in the last block are valid (may be zero).
  val terminateLastBlockBytes = UInt(3 bits)

  // Abort the currently ongoing packet.
  // Mutually exclusive with `terminate`.
  val abort = Bool()

  // Start a new packet.
  val start = Bool()
  // The index of the block *before* the first block of the new packet
  // (where the preamble/IPG would be).
  val startFirstBlockPos = UInt(2 bits)

  // The data of the blocks.
  val data = Bits(256 bits)
}

case class BlockDecoderSection(val pos: Int) extends Component {
  val io = new Bundle {
    val block = in port Block()
    val prev = in port DecoderState4()
    val next = out port DecoderState4()
  }

  io.next := io.prev
  when (io.block.isTermination()) {
    // Rotate data to start of block
    io.next.data(64*pos, 64 bits) := io.block.data.rotateRight(8)
  } otherwise {
    io.next.data(64*pos, 64 bits) := io.block.data
  }

  val terminate = io.prev.inPacket && io.block.isTermination()
  val abort = io.prev.inPacket && !(io.block.isData() || io.block.isTermination())
  val start = io.block.isValidStart()

  when (terminate) {
    io.next.inPacket := False
    // If the packet only started this cycle, it must be too short.
    // Therefore, just pretend it never happened.
    when (io.prev.start || io.prev.terminate || io.prev.abort) {
      io.next.start := False
    } otherwise {
      io.next.terminate := True
      io.next.terminateLastBlockPos := U(pos)
      io.next.terminateLastBlockBytes := io.block.getTerminationRemainder()
    }
  }

  when (abort) {
    io.next.inPacket := False
    // If the packet only started this cycle, it must be too short.
    // Therefore, just pretend it never happened.
    when (io.prev.start || io.prev.terminate || io.prev.abort) {
      io.next.start := False
    } otherwise {
      io.next.abort := True
    }
  }

  when (start) {
    // Note: Abort and Start can happen at the same time (when we hit a start block in the
    // middle of a packet). In that case, this assignment should win.
    io.next.start := True
    io.next.startFirstBlockPos := U(pos)
    io.next.inPacket := True
  }
}
 
case class BlockDecoder4() extends Component {
  val io = new Bundle {
    val input = slave Flow (Vec.fill(4)(Block()))
    val output = master Flow (DecoderState4())
  }

  val sections = (0 to 3).map(BlockDecoderSection(_)).toVector
  (0 to 3).map(i => sections(i).io.block := io.input.payload(i))
  (0 to 2).map(i => sections(i + 1).io.prev := sections(i).io.next)
  val inPacket = RegNextWhen(sections(3).io.next.inPacket, io.input.valid, False)
  sections(0).io.prev.assignDontCare()
  sections(0).io.prev.abort := False
  sections(0).io.prev.terminate := False
  sections(0).io.prev.start := False
  sections(0).io.prev.startedInPacket := inPacket
  sections(0).io.prev.inPacket := inPacket

  io.input.translateWith(sections(3).io.next) >-> io.output
}

object BlockDecoder4Verilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(BlockDecoder4())
}
