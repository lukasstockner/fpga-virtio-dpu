package spinalhdl.nicport
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class Block() extends Bundle {
  val header = Bits(2 bits)
  val data = Bits(64 bits)

  def isIdle(): Bool = {
    this.header === B"2'b01" && this.data === B"64'x000000000000001E"
  }

  def isValidStart(): Bool = {
    this.header === B"2'b01" && this.data === B"64'xd555555555555578"
  }

  def isOrderedSet(): Bool = {
    this.header === B"2'b01" && this.data(63 downto 36) === B"28'x0" && this.data(7 downto 0) === B"8'x4B"
  }

  def isData(): Bool = {
    this.header === B"2'b10"
  }

  def isTermination(): Bool = {
    this.header === B"2'b01" && List(0x87, 0x99, 0xAA, 0xB4, 0xCC, 0xD2, 0xE1, 0xFF).map(this.data(7 downto 0) === B(_, 8 bits)).orR
  }

  def getTerminationRemainder(): UInt = {
    this.data(6 downto 4).asUInt
  }

  def idle(): Block = {
    this.header := B"2'b01"
    this.data := B"64'x000000000000001E"
    this
  }

  def start(data: List[Int]): Block = {
    this.header := B"2'b01"
    // TODO: Separate bundle, toBits
    this.data := data
      .prepended(0x78)
      .map(B(_, 8 bits))
      .reduceLeft((l, h) => h ## l)
    this
  }

  def data(data: List[Int]): Block = {
    this.header := B"2'b10"
    // TODO: Separate bundle, toBits
    this.data := data.map(B(_, 8 bits)).reduceLeft((l, h) => h ## l)
    this
  }

  def data(data: Bits): Block = {
    this.header := B"2'b10"
    this.data := data
    this
  }

  def end(data: List[Int]): Block = {
    this.header := B"2'b01"
    // TODO: Separate bundle, toBits
    val tag = B(
      List(0x87, 0x99, 0xaa, 0xb4, 0xcc, 0xd2, 0xe1, 0xff)(data.length),
      8 bits
    )
    val content = data.length match {
      case 0 => B(0, 56 bits)
      case _ =>
        data.map(B(_, 8 bits)).reduceLeft((l, h) => h ## l).resize(56 bits)
    }
    this.data := content ## tag
    this
  }
}

case class Scramble(lanes: Int) extends Component {
  val io = new Bundle {
    val input = slave Stream (Vec.fill(lanes)(Block()))
    val output = master Stream (Vec.fill(lanes)(Block()))
  }

  val stateReg = Reg(Bits(58 bits))

  val inBlocks = io.input.payload
  val outBlocks = Vec.fill(lanes)(Block())
  var state = stateReg
  for (i <- 0 until lanes) {
    for (b <- 0 until 64) {
      val in = inBlocks(i).data(b)
      val out = in ^ (state(38) ^ state(57))
      outBlocks(i).data(b) := out

      state = state(56 downto 0) ## out
    }
    outBlocks(i).header := inBlocks(i).header
  }

  when(io.output.fire) {
    stateReg := state
  }
  io.output << io.input.translateWith(outBlocks)
}

case class Descramble(lanes: Int) extends Component {
  val io = new Bundle {
    val input = slave Flow (Vec.fill(lanes)(Block()))
    val output = master Flow (Vec.fill(lanes)(Block()))
  }

  val stateReg = Reg(Bits(58 bits))

  val inBlocks = io.input.payload
  val outBlocks = Vec.fill(lanes)(Block())
  var state = stateReg
  for (i <- 0 until lanes) {
    for (b <- 0 until 64) {
      val in = inBlocks(i).data(b)
      val out = in ^ (state(38) ^ state(57))
      outBlocks(i).data(b) := out

      state = state(56 downto 0) ## in
    }
    outBlocks(i).header := inBlocks(i).header
  }

  when(io.input.fire) {
    stateReg := state
  }
  io.output <-< io.input.translateWith(outBlocks)
}

case class RXStatus() extends Bundle {
  val numStarts = UInt(32 bits)
  val ctrl_header = Bool()
  val data_header = Bool()
  val idle_block = Bool()
  val start_block = Bool()
}

case class IdleTransmitter(marker: Long) extends Component {
  val io = new Bundle {
    val stream = master Stream (Block())
  }

  val inBlock = Block()
  inBlock.data := B"64'x000000000000001E"
  inBlock.header := B"2'b01"

  val scrambler = Scramble(1)
  scrambler.io.input.payload := Vec(Block().idle())
  // Scrambler input must always be valid.
  scrambler.io.input.valid := True

  val alignmentMarker = B(marker, 48 bits)
  val alignmentBlock = Block()
  alignmentBlock.data := (B"8'x00" ## alignmentMarker(
    47 downto 24
  ) ## B"8'x00" ## alignmentMarker(23 downto 0))
  alignmentBlock.header := B"2'b01"

  io.stream.valid := True

  val counter = Reg(UInt(14 bits), U(0))
  when(io.stream.fire) {
    counter := counter + 1
  }
  when(counter === U(0)) {
    io.stream.payload := alignmentBlock
  } otherwise {
    // No need to check valid here, scrambler must always be valid, we can't pause.
    io.stream.payload := scrambler.io.output.payload(0)
  }
}

case class WideEncoder(markerCounterWidth: BitCount) extends Component {
  val io = new Bundle {
    // Input must always be valid!
    val input = slave Stream (Vec.fill(4)(Block()))
    val output = master Stream (Vec.fill(4)(Block()))
  }

  val scrambler = Scramble(4)
  scrambler.io.input << io.input

  val alignmentBlocks = Vec.fill(4)(Block())
  for ((block, i) <- alignmentBlocks.zipWithIndex) {
    block.header := B"2'b01"
    val marker =
      List(B"24'x477690", B"24'xE6C4F0", B"24'x9B65C5", B"24'x3D79A2")(i)
    val bip3 = B"8'x00"
    block.data := (~bip3 ## ~marker ## bip3 ## marker)
  }

  io.output.valid := True

  val counter = Reg(UInt(markerCounterWidth), U(0))
  when(io.output.fire) {
    counter := counter + 1
  }
  when(counter === U(0)) {
    io.output.payload := alignmentBlocks
    // Stall scrambler (and therefore input) for one cycle
    scrambler.io.output.ready := False
  } otherwise {
    // No need to check valid here, scrambler must always be valid, we can't pause.
    io.output.payload := scrambler.io.output.payload
    scrambler.io.output.ready := io.output.fire
  }
}

case class PacketTransmitter() extends Component {
  val io = new Bundle {
    val sendPacket = in port Bool()

    val output = master Stream (Vec.fill(4)(Block()))
  }

  // Required
  io.output.valid := True
  // Default
  io.output.payload := Vec.fill(4)(Block().idle())

  val fsm = new StateMachine {
    val stateIdle: State = new State with EntryPoint {
      whenIsActive {
        when(io.sendPacket.edge()) {
          goto(stateSendA)
        }
      }
    }
    val stateSendA = new State {
      whenIsActive {
        io.output.payload := Vec(
          Block().start(List(0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0xd5)),
          Block().data(List(0x33, 0x33, 0x00, 0x00, 0x00, 0x01, 0xb2, 0xb2)),
          Block().data(List(0xb2, 0xb2, 0xb2, 0xb2, 0xc0, 0xca, 0xc0, 0x1a)),
          Block().data(List(0xc0, 0xca, 0xc0, 0x1a, 0xc0, 0xca, 0xc0, 0x1a))
        )
        when(io.output.fire) {
          goto(stateSendB)
        }
      }
    }
    val stateSendB = new State {
      whenIsActive {
        io.output.payload := Vec(
          Block().data(List(0xc0, 0xca, 0xc0, 0x1a, 0xc0, 0xca, 0xc0, 0x1a)),
          Block().data(List(0xc0, 0xca, 0xc0, 0x1a, 0xc0, 0xca, 0xc0, 0x1a)),
          Block().data(List(0xc0, 0xca, 0xc0, 0x1a, 0xc0, 0xca, 0xc0, 0x1a)),
          Block().data(List(0xc0, 0xca, 0xc0, 0x1a, 0xe1, 0x0e, 0xd4, 0xe7))
        )
        when(io.output.fire) {
          goto(stateSendEnd)
        }
      }
    }
    val stateSendEnd = new State {
      whenIsActive {
        io.output.payload := Vec(
          Block().end(List()),
          Block().idle(),
          Block().idle(),
          Block().idle()
        )
        when(io.output.fire) {
          goto(stateIdle)
        }
      }
    }
  }
}
