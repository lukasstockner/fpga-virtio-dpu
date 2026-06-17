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
    val in_data = slave Stream (Vec.fill(lanes)(Block()))
    val out_data = master Stream (Vec.fill(lanes)(Block()))
  }

  val stateReg = Reg(Bits(58 bits))

  val inBlocks = io.in_data.payload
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

  when(io.out_data.fire) {
    stateReg := state
  }
  io.out_data << io.in_data.translateWith(outBlocks)
}

case class Descramble(lanes: Int) extends Component {
  val io = new Bundle {
    val in_data = slave Stream (Vec.fill(lanes)(Block()))
    val out_data = master Stream (Vec.fill(lanes)(Block()))
  }

  val stateReg = Reg(Bits(58 bits))

  val inBlocks = io.in_data.payload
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

  when(io.in_data.fire) {
    stateReg := state
  }
  io.out_data << io.in_data.translateWith(outBlocks).m2sPipe()
}

case class RXStatus() extends Bundle {
  val numStarts = UInt(32 bits)
  val ctrl_header = Bool()
  val data_header = Bool()
  val idle_block = Bool()
  val start_block = Bool()
}

case class RXDetector() extends Component {
  val init = RXStatus()
  init.assignFromBits(B"36'x0")
  val io = new Bundle {
    val stream = slave Flow (Block())
    val status = out port Reg(RXStatus(), init)
  }

  val descrambler = Descramble(64)
  descrambler.io.in_data << io.stream.map(Vec(_)).toStream

  val numStarts = Reg(UInt(32 bits), U(0))
  when(io.status.start_block) {
    numStarts := numStarts + 1
  }

  descrambler.io.out_data.ready := True
  when(descrambler.io.out_data.fire) {
    val block = descrambler.io.out_data.payload(0)
    io.status.ctrl_header := (block.header === B"2'b01")
    io.status.data_header := (block.header === B"2'b10")
    io.status.idle_block := io.status.ctrl_header && (block.data === B"64'x000000000000001E")
    io.status.start_block := io.status.ctrl_header && (block.data(
      7 downto 0
    ) === B"8'x78")
    when(io.status.start_block) {
      io.status.numStarts := io.status.numStarts + 1
    }
  }
}

case class WideRxDecoder() extends Component {
  val io = new Bundle {
    val input = slave Stream (Vec.fill(4)(Block()))
    val idleBlocks = out port Reg(UInt(64 bits), U(0))
    val orderedBlocks = out port Reg(UInt(64 bits), U(0))
    val packetBlocks = out port Reg(UInt(64 bits), U(0))
    val invalidBlocks = out port Reg(UInt(64 bits), U(0))
    val pushBlocks = master Stream (Block())
  }

  val descrambler = Descramble(4)
  descrambler.io.in_data << io.input

  val pushBlock = Bits(4 bits)
  pushBlock.clearAll()

  val blocks = descrambler.io.out_data.payload
  descrambler.io.out_data.ready := True
  when(descrambler.io.out_data.fire) {
    val ctrlBlock = blocks.map(_.header === B"2'b01").asBits
    val dataBlock = blocks.map(_.header === B"2'b10").asBits

    val endTypes = List(0x87, 0x99, 0xAA, 0xB4, 0xCC, 0xD2, 0xE1, 0xFF)

    val idleBlock = ctrlBlock & blocks.map(_.data === B"64'x000000000000001E").asBits
    val startBlock = ctrlBlock & blocks.map(_.data(7 downto 0) === B"8'x78").asBits
    val endBlock = ctrlBlock & blocks.map(data => endTypes.map(data.data(7 downto 0) === B(_, 8 bits)).orR).asBits
    val orderedBlock = ctrlBlock & blocks.map(_.data(7 downto 0) === B"8'x4b").asBits & blocks.map(_.data(63 downto 36) === B"28'x0").asBits

    val packetBlock = startBlock | dataBlock | endBlock
    val invalidBlock = ~(idleBlock | packetBlock | orderedBlock)

    pushBlock := packetBlock

    io.idleBlocks := io.idleBlocks + CountOne(idleBlock)
    io.orderedBlocks := io.orderedBlocks + CountOne(orderedBlock)
    io.packetBlocks := io.packetBlocks + CountOne(packetBlock)
    io.invalidBlocks := io.invalidBlocks + CountOne(invalidBlock)
  }

  val pushBlocks = (0 until 4).map(i => {
    val stream = Stream(Block())
    stream.valid := pushBlock(i)
    stream.payload := blocks(i)
    stream.queue(512) // Hope this is enough to buffer bursts, TODO remove
  })
  // TODO: Fix packets getting wrong order?
  val pushBlockMerged = StreamArbiterFactory.roundRobin.noLock.on(pushBlocks)
  io.pushBlocks << pushBlockMerged
}

case class WideRxDetector() extends Component {
  val init = RXStatus()
  init.assignFromBits(B"36'x0")
  val io = new Bundle {
    val aligned = slave Stream (Vec.fill(4)(Block()))
    val status = out port Reg(RXStatus(), init)
  }

  val descrambler = Descramble(4)
  descrambler.io.in_data << io.aligned

  descrambler.io.out_data.ready := True
  when(descrambler.io.out_data.fire) {
    val blocks = descrambler.io.out_data.payload
    val ctrlHeader = blocks.map(_.header === B"2'b01").asBits
    val dataHeader = blocks.map(_.header === B"2'b10").asBits
    val idleBlock =
      ctrlHeader & blocks.map(_.data === B"64'x000000000000001E").asBits
    val startBlock =
      ctrlHeader & blocks.map(_.data(7 downto 0) === B"8'x78").asBits
    io.status.ctrl_header := ctrlHeader.orR
    io.status.data_header := dataHeader.orR
    io.status.idle_block := idleBlock.orR
    io.status.start_block := startBlock.orR
    io.status.numStarts := io.status.numStarts + CountOne(startBlock)
  }
}

case class IdleTransmitter(marker: Long) extends Component {
  val io = new Bundle {
    val stream = master Stream (Block())
  }

  val inBlock = Block()
  inBlock.data := B"64'x000000000000001E"
  inBlock.header := B"2'b01"

  val scrambler = Scramble(1)
  scrambler.io.in_data.payload := Vec(Block().idle())
  // Scrambler input must always be valid.
  scrambler.io.in_data.valid := True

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
    io.stream.payload := scrambler.io.out_data.payload(0)
  }
}

case class WideEncoder(markerCounterWidth: BitCount) extends Component {
  val io = new Bundle {
    // Input must always be valid!
    val input = slave Stream (Vec.fill(4)(Block()))
    val output = master Stream (Vec.fill(4)(Block()))
  }

  val scrambler = Scramble(4)
  scrambler.io.in_data << io.input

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
    scrambler.io.out_data.ready := False
  } otherwise {
    // No need to check valid here, scrambler must always be valid, we can't pause.
    io.output.payload := scrambler.io.out_data.payload
    scrambler.io.out_data.ready := io.output.fire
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
          Block().data(List(0xc0, 0xca, 0xc0, 0x1a, 0xfc, 0x01, 0xa2, 0x9c))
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
