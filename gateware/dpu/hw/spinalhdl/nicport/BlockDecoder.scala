package spinalhdl.nicport
import spinal.core._
import spinal.lib._
import scala.collection.mutable.ListBuffer

case class DecoderState(var packetActive: Boolean, val output: PacketStream) {
  val ActionIgnore = 0
  val ActionData = 1
  val ActionRollback = 2
  val ActionCommit = 3

  // How many ordered set errors we saw
  var orderedSetErrors: Int = 0
  // How many other errors we saw
  var otherErrors: Int = 0

  // Action to take on each block of data
  var action: ListBuffer[Int] = ListBuffer()

  // Cases:
  // First terminate: Keep data so far, add terminate action
  // First abort: Maybe clear all so far, add rollback action
  // Terminate after terminate: Clear data AFTER first terminate
  // Terminate after abort: Clear data AFTER first abort
  // Abort after terminate: Clear data AFTER first terminate
  // Abort after abort: Clear data AFTER first abort
  //
  // So:
  // - Add state variable for "position of first terminate/abort"
  // - If absent, it's first terminate/abort
  // - If present, just clear after it
  var keepUpTo: Int = -1

  def dup(): DecoderState = {
    val next = this.copy()
    next.action = this.action.clone()
    next.keepUpTo = this.keepUpTo
    next.packetActive = this.packetActive
    next.orderedSetErrors = this.orderedSetErrors
    next.otherErrors = this.otherErrors
    next
  }

  def orderedStateError(): DecoderState = {
    val next = this.dup()
    next.orderedSetErrors += 1
    next
  }

  def otherError(): DecoderState = {
    val next = this.dup()
    next.otherErrors += 1
    next
  }

  def toIdle(): DecoderState = {
    val next = this.dup()
    assert(this.packetActive)
    next.packetActive = false
    next
  }

  def toPacket(): DecoderState = {
    val next = this.dup()
    assert(!this.packetActive)
    next.packetActive = true
    next
  }

  def data(): DecoderState = {
    val next = this.dup()
    next.action += ActionData
    next
  }

  def noData(): DecoderState = {
    val next = this.dup()
    next.action += ActionIgnore
    next
  }

  def terminate(): DecoderState = {
    val next = this.dup()
    if (next.keepUpTo >= 0) {
      // We already terminated/aborted a packet, so current packet must be undersized.
      // Therefore, pretend everything since was idle.
      for (i <- next.keepUpTo+1 until next.action.length) {
        next.action(i) = ActionIgnore
      }
      next.action += ActionIgnore
    } else {
      next.keepUpTo = next.action.length
      next.action += ActionCommit
    }
    next
  }

  def abort(): DecoderState = {
    val next = this.dup()
    if (next.keepUpTo >= 0) {
      // We already terminated/aborted a packet, therefore, pretend everything since was idle.
      for (i <- next.keepUpTo+1 until next.action.length) {
        next.action(i) = ActionIgnore
      }
      next.action += ActionIgnore
    } else {
      next.keepUpTo = next.action.length
      next.action += ActionRollback
    }
    next
  }
}

case class PacketStream(qws: Int) extends Bundle {
  val action = Vec.fill(qws)(UInt(2 bits))
  val data = Vec.fill(qws)(Bits(64 bits))
  val terminateLength = Vec.fill(qws)(UInt(3 bits))
}

case class BlockDecoder(qws: Int) extends Component {
  val io = new Bundle {
    val input = slave Stream (Vec.fill(qws)(Block()))
    val output = master Stream (PacketStream(qws))
  }

  val activePacket = Reg(Bool())

  val descrambler = Descramble(4)
  descrambler.io.in_data << io.input

  descrambler.io.out_data.map(blocks => {
    val output = PacketStream(qws)
    output.data := Vec.fill(qws)(B(0))
    output.action := Vec.fill(qws)(U(0, 2 bits)) // TODO ActionIgnore
    output.terminateLength := Vec.fill(qws)(U(0, 3 bits))
    when (activePacket) {
      step(blocks, 0, DecoderState(true, output))
    } otherwise {
      step(blocks, 0, DecoderState(false, output))
    }
    output
  }) <> io.output

  val orderedSetErrors = Reg(UInt(64 bits)) init 0
  val otherErrors = Reg(UInt(64 bits)) init 0

  def step(blocks: Vec[Block], index: Int, state: DecoderState) {
    if (index == qws) {
      if (state.packetActive) {
        activePacket := True
      } else {
        activePacket := False
      }

      //println(orderedSetErrors)
      //orderedSetErrors := orderedSetErrors + U(state.orderedSetErrors)
      //otherErrors := otherErrors + U(state.otherErrors)

      for (i <- 0 until qws) {
        state.output.data(i) := blocks(i).data
        state.output.terminateLength(i) := blocks(i).getTerminationRemainder()
        state.output.action(i) := U(state.action(i), 2 bits)
      }
    } else {
      val block = blocks(index)
      if (state.packetActive) {
        when (block.isData()) {
          step(blocks, index + 1, state.data())
        } elsewhen (block.isTermination()) {
          step(blocks, index + 1, state.terminate().toIdle())
        } elsewhen (block.isOrderedSet()) {
          step(blocks, index + 1, state.toIdle().abort().orderedStateError())
        } otherwise { // ValidStart/Idle/Other
          step(blocks, index + 1, state.toIdle().abort().otherError())
        }
      } else {
        val block = blocks(index)
        when (block.isValidStart()) {
          step(blocks, index + 1, state.noData().toPacket())
        } elsewhen (block.isOrderedSet()) {
          step(blocks, index + 1, state.noData().orderedStateError())
        } elsewhen (!block.isIdle()) { // Data/Termination/Other
          step(blocks, index + 1, state.noData().otherError())
        } otherwise {
          step(blocks, index + 1, state.noData())
        }
      }
    }
  }
}

object BlockDecoderVerilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(BlockDecoder(4))
}
