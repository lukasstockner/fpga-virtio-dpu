package spinalhdl.nicport
import spinal.core._
import spinal.lib._

case class Gearbox66x66() extends Component {
  val io = new Bundle {
    val in_data = in port Bits(66 bits)
    val slip = in port Bool()
    val out_data = out port Reg(Bits(66 bits))
  }

  val prev_data = RegNext(io.in_data)
  val pos = Reg(UInt(7 bits), U(0))
  when (io.slip) {
    when (pos === 65) {
        pos := 0
    } otherwise {
        pos := pos + 1
    }
  }

  // pos = 0 => in_data(65 downto 0)
  // pos = 1 => prev_data(0) ## in_data(65 downto 1)
  // pos = 2 => prev_data(1 downto 0) ## in_data(65 downto 2)
  // ...
  // pos = 64 => prev_data(63 downto 0) ## in_data(65 downto 64)
  // pos = 65 => prev_data(64 downto 0) ## in_data(65)
  // pos = 66 => prev_data(65 downto 0) // invalid, wraps to pos = 0
//   val outputs = (0 to 65).map(i => prev_data(i-1 downto 0) ## io.in_data(65 downto i)).toList
//   io.out_data := outputs(pos)
    io.out_data := (prev_data ## io.in_data)(pos, 66 bits)
}
