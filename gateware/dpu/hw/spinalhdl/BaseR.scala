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
  val ctrl_header = Bool()
  val data_header = Bool()
  val idle_block = Bool()
  val start_block = Bool()
  val lane_alignment = Bits(4 bits)
}

case class RXDetector() extends Component {
  val io = new Bundle {
    val header = in port Bits(2 bits)
    val data = in port Bits(64 bits)

    val status_rx = out port Reg(RXStatus())
  }

  val alignment = Reg(Bits(4 bits), B"4'x0")

  val descrambler = Descramble()
  descrambler.io.in_data := io.data

  val markerData = io.data(55 downto 32) ## io.data(23 downto 0)
  when (markerData === B"48'xB8896F477690") {
    alignment(0) := True
  }
  when (markerData === B"48'x193B0FE6C4F0") {
    alignment(1) := True
  }
  when (markerData === B"48'x649A3A9B65C5") {
    alignment(2) := True
  }
  when (markerData === B"48'xC2865D3D79A2") {
    alignment(3) := True
  }

  io.status_rx.ctrl_header := (io.header === B"2'b01")
  io.status_rx.data_header := (io.header === B"2'b10")
  io.status_rx.idle_block := (descrambler.io.out_data === B"64'x000000000000001E")
  io.status_rx.start_block := (descrambler.io.out_data(7 downto 0) === B"8'x78")
  io.status_rx.lane_alignment := alignment

  noIoPrefix()
}

case class IdleTransmitter() extends Component {
  val io = new Bundle {
    val header = out port Bits(2 bits)
    val data = out port Bits(64 bits)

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

  val counter = Reg(UInt(14 bits), U(0))
  counter := counter + 1
  when (counter === U(0)) {
    io.data := alignmentBlock
  } otherwise {
    io.data := scrambler.io.out_data
  }

  io.header := Mux(io.config_idle_pattern(2), B"2'b10", B"2'b01")

  noIoPrefix()
}
