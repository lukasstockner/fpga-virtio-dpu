package loopback
import spinal.core._
import spinal.lib._

case class Scramble() extends Component {
  val io = new Bundle {
    val in_data = in port Bits(64 bits)
    val out_data = out port Reg(Bits(64 bits))
  }

  val stateReg = Reg(Bits(58 bits))

  var state = stateReg
  for (i <- 0 to 63) {
    val in = io.in_data(i)
    val out = in ^ (state(38) ^ state(57))
    io.out_data(i) := out

    state = state(56 downto 0) ## out
  }
  // TODO: Selective disable (for e.g. alignment) in a way that's compatible with pipelining
  stateReg := state
}

case class Descramble(lanes: Int) extends Component {
  val io = new Bundle {
    val in_data = slave Stream(Vec.fill(lanes)(Block()))
    val out_data = master Stream(Vec.fill(lanes)(Block()))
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

  when (io.in_data.fire) {
    stateReg := state
  }
  io.out_data << io.in_data.translateWith(outBlocks)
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
    val stream = slave Flow(Block())
    val status = out port Reg(RXStatus(), init)
  }

  val descrambler = Descramble(64)
  descrambler.io.in_data << io.stream.map(Vec(_)).toStream

  val numStarts = Reg(UInt(32 bits), U(0))
  when (io.status.start_block) {
    numStarts := numStarts + 1
  }

  descrambler.io.out_data.ready := True
  when (descrambler.io.out_data.fire) {
    val block = descrambler.io.out_data.payload(0)
    io.status.ctrl_header := (block.header === B"2'b01")
    io.status.data_header := (block.header === B"2'b10")
    io.status.idle_block := io.status.ctrl_header && (block.data === B"64'x000000000000001E")
    io.status.start_block := io.status.ctrl_header && (block.data(7 downto 0) === B"8'x78")
    when (io.status.start_block) {
      io.status.numStarts := io.status.numStarts + 1
    }
  }

  noIoPrefix()
}

case class WideRxDetector() extends Component {
  val init = RXStatus()
  init.assignFromBits(B"36'x0")
  val io = new Bundle {
    val aligned = slave Stream(Vec.fill(4)(Block()))
    val status = out port Reg(RXStatus(), init)
  }

  val descrambler = Descramble(4)
  descrambler.io.in_data << io.aligned

  descrambler.io.out_data.ready := True
  when (descrambler.io.out_data.fire) {
    val blocks = descrambler.io.out_data.payload
    val ctrlHeader = blocks.map(_.header === B"2'b01").asBits
    val dataHeader = blocks.map(_.header === B"2'b10").asBits
    val idleBlock = ctrlHeader & blocks.map(_.data === B"64'x000000000000001E").asBits
    val startBlock = ctrlHeader & blocks.map(_.data(7 downto 0) === B"8'x78").asBits
    io.status.ctrl_header := ctrlHeader.orR
    io.status.data_header := dataHeader.orR
    io.status.idle_block := idleBlock.orR
    io.status.start_block := startBlock.orR
    io.status.numStarts := io.status.numStarts + CountOne(startBlock)
  }
}

case class IdleTransmitter(marker: Long) extends Component {
  val io = new Bundle {
    val stream = master Stream(Block())
  }

  val scrambler = Scramble()
  scrambler.io.in_data := B"64'x000000000000001E"

  val alignmentMarker = B(marker, 48 bits)
  val alignmentBlock = (B"8'x00" ## alignmentMarker(47 downto 24) ## B"8'x00" ## alignmentMarker(23 downto 0))

  io.stream.payload.setAsReg()
  io.stream.valid := True

  val counter = Reg(UInt(14 bits), U(0))
  when (io.stream.fire) {
    counter := counter + 1
  }
  when (counter === U(0)) {
    io.stream.payload.data := alignmentBlock
  } otherwise {
    io.stream.payload.data := scrambler.io.out_data
  }
  io.stream.payload.header := B"2'b01"

  noIoPrefix()
}
