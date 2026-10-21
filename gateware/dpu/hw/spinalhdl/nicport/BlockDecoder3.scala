package spinalhdl.nicport
import spinal.core._
import spinal.lib._

case class DecoderState3(var inPacket: Boolean, val output: PacketStream3) {
  // How many ordered set errors we saw
  var orderedSetErrors: Int = 0
  // How many other errors we saw
  var otherErrors: Int = 0

  var abort: Boolean = false

  var terminate: Boolean = false
  var terminateLastBlockPos: Int = -1
  var terminateLastBlockBytes: UInt = null

  var start = false
  var startFirstBlockPos = -1

  def dup(): DecoderState3 = {
    val next = this.copy()
    next.orderedSetErrors = this.orderedSetErrors
    next.otherErrors = this.otherErrors
    next.abort = this.abort
    next.terminate = this.terminate
    next.terminateLastBlockPos = this.terminateLastBlockPos
    next.terminateLastBlockBytes = this.terminateLastBlockBytes
    next.start = this.start
    next.startFirstBlockPos = this.startFirstBlockPos
    next
  }

  def orderedStateError(): DecoderState3 = {
    val next = this.dup()
    next.orderedSetErrors += 1
    next
  }

  def otherError(): DecoderState3 = {
    val next = this.dup()
    next.otherErrors += 1
    next
  }

  def terminatePacket(blockPos: Int, length: UInt): DecoderState3 = {
    val next = this.dup()
    assert(this.inPacket)
    if (next.start || this.terminate || this.abort) {
      // The packet only started this cycle, so it must be too short.
      // Therefore, just pretend it never happened.
      next.start = false
    } else {
      next.terminate = true
      next.terminateLastBlockPos = blockPos
      next.terminateLastBlockBytes = length
    }
    next.inPacket = false
    next
  }

  def abortPacket(): DecoderState3 = {
    val next = this.dup()
    assert(this.inPacket)
    if (next.start || this.terminate || this.abort) {
      // The packet only started this cycle, so it must be too short.
      // Therefore, just pretend it never happened.
      next.start = false
    } else {
      next.abort = true
    }
    next.inPacket = false
    next
  }

  def startPacket(blockPos: Int): DecoderState3 = {
    val next = this.dup()
    assert(!this.inPacket)
    assert(!this.start)
    next.start = true
    next.startFirstBlockPos = blockPos
    next.inPacket = true
    next
  }
}

case class PacketStream3() extends Bundle {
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
  // The index one of the block *before* the first block of the new packet
  // (where the preamble/IPG would be).
  val startFirstBlockPos = UInt(2 bits)
}

case class BlockDecoder3() extends Component {
  val io = new Bundle {
    val input = slave Stream (Vec.fill(4)(Block()))
    val output = master Stream (PacketStream3())
  }

  val blocks = Stream (Vec.fill(4)(Block()))
  //val descrambler = Descramble(4)
  //descrambler.io.in_data << io.input
  //descrambler.io.out_data >> blocks
  io.input >> blocks

  val packetInfo = PacketStream3()
  val packetInfoStream = blocks.translateWith(packetInfo)
  val nextActivePacket = Bool()
  val activePacket = RegNextWhen(nextActivePacket, packetInfoStream.fire, False)
  when (activePacket) {
    step(blocks.payload, DecoderState3(true, packetInfo))
  } otherwise {
    step(blocks.payload, DecoderState3(false, packetInfo))
  }
  packetInfoStream >-> io.output

  val orderedSetErrors = Reg(UInt(64 bits)) init 0
  val otherErrors = Reg(UInt(64 bits)) init 0

  def step(blocks: Vec[Block], state: DecoderState3) {
    if (blocks.length == 0) {
      if (state.inPacket) {
        nextActivePacket := True
      } else {
        nextActivePacket := False
      }

      state.output.abort := Bool(state.abort)
      state.output.terminate := Bool(state.terminate)
      if (state.terminate) {
        state.output.terminateLastBlockPos := U(state.terminateLastBlockPos)
        state.output.terminateLastBlockBytes := state.terminateLastBlockBytes
      } else {
        state.output.terminateLastBlockPos.assignDontCare()
        state.output.terminateLastBlockBytes.assignDontCare()
      }
      state.output.start := Bool(state.start)
      if (state.start) {
        state.output.startFirstBlockPos := state.startFirstBlockPos
      } else {
        state.output.startFirstBlockPos.assignDontCare()
      }
    } else {
      val block = blocks(0)
      val next = blocks(1 until blocks.length)
      if (state.inPacket) {
        when (block.isData()) {
          step(next, state)
        } elsewhen (block.isTermination()) {
          step(next, state.terminatePacket(4 - blocks.length, block.getTerminationRemainder()))
        } elsewhen (block.isOrderedSet()) {
          step(next, state.abortPacket().orderedStateError())
        } elsewhen (block.isValidStart()) {
          // Technically the standard says otherwise, but meh.
          // On any start in the middle of a packet, just abort the current
          // packet and start the new one.
          step(next, state.abortPacket().startPacket(4 - blocks.length).otherError())
        } otherwise { // Idle/Other
          step(next, state.abortPacket().otherError())
        }
      } else {
        val block = blocks(0)
        val next = blocks(1 until blocks.length)
        when (block.isValidStart()) {
          step(next, state.startPacket(4 - blocks.length))
        } elsewhen (block.isOrderedSet()) {
          step(next, state.orderedStateError())
        } elsewhen (!block.isIdle()) { // Data/Termination/Other
          step(next, state.otherError())
        } otherwise {
          step(next, state)
        }
      }
    }
  }
}

object BlockDecoder3Verilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(BlockDecoder3())
}
