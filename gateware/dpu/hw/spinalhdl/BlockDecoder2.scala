package loopback
import spinal.core._
import spinal.lib._

case class DecoderState2(val startedWithPacket: Boolean, var packetActive: Boolean, val output: PacketStream2, val nextActivePacket: Bool) {
  // How many ordered set errors we saw
  var orderedSetErrors: Int = 0
  // How many other errors we saw
  var otherErrors: Int = 0

  // Abort the currently active packet (mutually exclusive with finalizePacket)
  var abortPacket: Boolean = false
  // Terminate the currently active packet (mutually exclusive with abortPacket)
  var terminatePacket: Boolean = false

  // Which QW of outputData contains the partial QW.
  // Ignored if terminatePacket is false.
  var terminateQW: Int = -1

  var terminateLength: UInt = UInt(0 bits)
  var outputData: Bits = Bits(0 bits)

  def dup(): DecoderState2 = {
    val next = this.copy()
    next.orderedSetErrors = this.orderedSetErrors
    next.otherErrors = this.otherErrors
    next.abortPacket = this.abortPacket
    next.terminatePacket = this.terminatePacket
    next.terminateQW = this.terminateQW
    next.terminateLength = CombInit(this.terminateLength)
    next.outputData = CombInit(this.outputData)
    next
  }

  def orderedStateError(): DecoderState2 = {
    val next = this.dup()
    next.orderedSetErrors += 1
    next
  }

  def otherError(): DecoderState2 = {
    val next = this.dup()
    next.otherErrors += 1
    next
  }

  def toIdle(): DecoderState2 = {
    val next = this.dup()
    assert(this.packetActive)
    next.packetActive = false
    next
  }

  def toPacket(): DecoderState2 = {
    val next = this.dup()
    assert(!this.packetActive)
    next.packetActive = true
    next
  }

  def push(data: Bits): DecoderState2 = {
    val next = this.dup()
    assert(data.getBitsWidth == 64)
    next.outputData = data ## this.outputData
    next
  }

  def terminate(data: Bits, length: UInt): DecoderState2 = {
    val next = this.dup()
    assert(data.getBitsWidth == 64)
    assert(length.getBitsWidth == 3)
    if (!this.startedWithPacket) {
      // No ongoing packet, this packet must be too short.
      // Discard the data we accumulated.
      next.outputData = Bits(0 bits)
    } else if (this.terminatePacket) {
      assert(this.terminateQW >= 0)
      assert(this.terminateLength.getBitsWidth > 0)
      // Already terminated once, this packet must be too short.
      // Discard the data we accumulated since.
      next.outputData = this.outputData((64*this.terminateQW + 63) downto 0)
    } else if (this.abortPacket) {
      // Already aborted once, this packet must be too short.
      // Discard the data we accumulated.
      next.outputData = Bits(0 bits)
    } else {
      assert(this.terminateQW < 0)
      assert(this.terminateLength.getBitsWidth == 0)
      assert(this.outputData.getBitsWidth % 64 == 0)
      next.terminatePacket = true
      next.terminateQW = this.outputData.getBitsWidth / 64;
      next.outputData = data ## this.outputData
      next.terminateLength = length
    }
    next
  }

  def abort(): DecoderState2 = {
    val next = this.dup()
    if (!this.startedWithPacket) {
      // No ongoing packet, this packet must be too short.
      // Discard the data we accumulated.
      next.outputData = Bits(0 bits)
    } else if (this.terminatePacket) {
      assert(this.terminateQW >= 0)
      assert(this.terminateLength.getBitsWidth > 0)
      // Already terminated once, this packet must be too short.
      // Discard the data we accumulated since.
      next.outputData = this.outputData((64*this.terminateQW + 63) downto 0)
    } else if (this.abortPacket) {
      // Already aborted once, this packet must be too short.
      // Discard the data we accumulated since.
      next.outputData = Bits(0 bits)
    } else {
      assert(this.terminateQW < 0)
      assert(this.terminateLength.getBitsWidth == 0)
      assert(this.outputData.getBitsWidth % 64 == 0)
      next.abortPacket = true
      next.outputData = Bits(0 bits)
    }
    next
  }
}

case class PacketStream2(qws: Int) extends Bundle {
  // 0: Write validQWs of data
  // 1: Abort current packet, write validQWs of data
  // 2: Write (terminateQW+1) of data, mask last based on terminateLength,
  //    terminate current packet, write (validQWs - terminateQW - 1) of data
  val existingAction = UInt(2 bits)

  val terminateLength = UInt(3 bits)
  val terminateQW = UInt(BigInt(qws - 1).bitLength bits)

  val validQWs = UInt(BigInt(qws).bitLength bits)
  val dataOut = Bits((64 * qws) bits)
}

case class BlockDecoder2(qws: Int) extends Component {
  val io = new Bundle {
    val input = slave Stream (Vec.fill(qws)(Block()))
    val output = master Stream (PacketStream2(qws))
  }

  val blocks = Stream (Vec.fill(qws)(Block()))
  //val descrambler = Descramble(4)
  //descrambler.io.in_data << io.input
  //descrambler.io.out_data >> blocks
  io.input >> blocks

  val packetInfo = PacketStream2(qws)
  val packetInfoStream = blocks.translateWith(packetInfo)
  val nextActivePacket = Bool()
  val activePacket = RegNextWhen(nextActivePacket, packetInfoStream.fire, False)
  when (activePacket) {
    step(blocks.payload, DecoderState2(true, true, packetInfo, nextActivePacket))
  } otherwise {
    step(blocks.payload, DecoderState2(false, false, packetInfo, nextActivePacket))
  }
  packetInfoStream >-> io.output

  val orderedSetErrors = Reg(UInt(64 bits)) init 0
  val otherErrors = Reg(UInt(64 bits)) init 0

  def step(blocks: Vec[Block], state: DecoderState2) {
    if (blocks.length == 0) {
      if (state.packetActive) {
        state.nextActivePacket := True
      } else {
        state.nextActivePacket := False
      }

      //println(orderedSetErrors)
      //orderedSetErrors := orderedSetErrors + U(state.orderedSetErrors)
      //otherErrors := otherErrors + U(state.otherErrors)

      assert(state.outputData.getBitsWidth % 64 == 0)
      state.output.validQWs := U(state.outputData.getBitsWidth / 64)
      state.output.dataOut := state.outputData.resize(256 bits)
      if (state.abortPacket) {
        state.output.existingAction := U(1)
        state.output.terminateLength := U(0)
        state.output.terminateQW := U(0)
      } else if (state.terminatePacket) {
        state.output.existingAction := U(2)
        state.output.terminateLength := state.terminateLength
        state.output.terminateQW := U(state.terminateQW)
      } else {
        state.output.existingAction := U(0)
        state.output.terminateLength := U(0)
        state.output.terminateQW := U(0)
      }
      // TODO act on state
    } else {
      val block = blocks(0)
      val next = blocks(1 until blocks.length)
      if (state.packetActive) {
        when (block.isData()) {
          step(next, state.push(block.data))
        } elsewhen (block.isTermination()) {
          step(next, state.terminate(block.data, block.getTerminationRemainder()).toIdle())
        } elsewhen (block.isOrderedSet()) {
          step(next, state.toIdle().abort().orderedStateError())
        } elsewhen (block.isValidStart()) {
          // Technically the standard says otherwise, but meh.
          // On any start in the middle of a packet, just abort the current
          // packet and start the new one.
          step(next, state.abort().otherError())
        } otherwise { // Idle/Other
          step(next, state.toIdle().abort().otherError())
        }
      } else {
        val block = blocks(0)
        val next = blocks(1 until blocks.length)
        when (block.isValidStart()) {
          step(next, state.toPacket())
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

object BlockDecoder2Verilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(BlockDecoder2(4))
}
