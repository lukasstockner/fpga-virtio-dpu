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
    state = state(0 to 56) ## out
  }
  // TODO: Selective disable (for e.g. alignment) in a way that's compatible with pipelining
  stateReg := state
}

case class Descramble() extends Component {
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
    state = state(0 to 56) ## in
  }
  stateReg := state
}

case class RXStatus() extends Bundle {
  val numStarts = UInt(32 bits)
  val ctrl_header = Bool()
  val data_header = Bool()
  val idle_block = Bool()
  val start_block = Bool()
}

case class RXDetector() extends Component {
  val io = new Bundle {
    val stream = slave Flow(Block())
    val status = out port Reg(RXStatus())
  }

  val descrambler = Descramble()
  descrambler.io.in_data := io.stream.payload.data

  val numStarts = Reg(UInt(32 bits), U(0))
  when (io.status.start_block) {
    numStarts := numStarts + 1
  }

  io.status.ctrl_header := (io.stream.payload.header === B"2'b01")
  io.status.data_header := (io.stream.payload.header === B"2'b10")
  io.status.idle_block := io.status.ctrl_header && (descrambler.io.out_data === B"64'x000000000000001E")
  io.status.start_block := io.status.ctrl_header && (descrambler.io.out_data(7 downto 0) === B"8'x78")
  io.status.numStarts := numStarts

  noIoPrefix()
}

case class IdleTransmitter() extends Component {
  val io = new Bundle {
    val stream = master Stream(Block())

    val config_idle_pattern = in port Bits(4 bits)
  }

  val scrambler = Scramble()
  scrambler.io.in_data := io.config_idle_pattern(0 to 1).mux(
      B"2'b00" -> B"64'x000000000000001E",
      B"2'b01" -> B"64'x000000000000001E", // TODO
      B"2'b10" -> B"64'x000000000000001E",
      default -> B"64'x000000000000001E",
  )

  val alignmentMarker = io.config_idle_pattern(0 to 1).mux(
      B"2'b00" -> B"48'xB8896F477690",
      B"2'b01" -> B"48'x193B0FE6C4F0",
      B"2'b10" -> B"48'x649A3A9B65C5",
      default -> B"48'xC2865D3D79A2",
  )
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
  io.stream.payload.header := Mux(io.config_idle_pattern(2), B"2'b10", B"2'b01")


  noIoPrefix()
}
