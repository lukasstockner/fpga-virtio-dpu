package spinalhdl.ip

import spinal.core._
import spinal.lib._

case class TLP_ILA[T <: Data](userType: HardType[T], ident: String) extends BlackBox {
  val io = new Bundle {
    val probe0 = in port Bool()
    val probe1 = in port Bool()
    val probe2 = in port Bool()
    val probe3 = in port Bits(128 bits)
    val probe4 = in port Bits(4 bits)
    val probe5 = in port Bits(userType.getBitsWidth bits)
    val trig_in = in port Bool()
    val trig_in_ack = out port Bool()
    val clk = in port Bool()
  }

  mapCurrentClockDomain(io.clk)

  ClockDomainTag(this.clockDomain)(
    io.probe0,
    io.probe1,
    io.probe2,
    io.probe3,
    io.probe4,
    io.probe5,
  )

  def connect(stream: Stream[Fragment[TLP[T]]]): Unit = {
    io.probe0 := stream.valid
    io.probe1 := stream.ready
    io.probe2 := stream.payload.last
    io.probe3 := stream.payload.fragment.data
    io.probe4 := stream.payload.fragment.keep_dw
    io.probe5 := stream.payload.fragment.user.asBits
    io.trig_in := stream.fire
  }

  noIoPrefix()
  setBlackBoxName("ila_" + ident)
}

object TLP_ILA {
    def apply[T <: Data](stream: Stream[Fragment[TLP[T]]], ident: String): TLP_ILA[T] = {
        val tlp = new TLP_ILA(stream.payload.fragment.userType, ident)
        tlp.setName("tlp_ila_" + ident, weak = true)
        tlp.connect(stream)
        tlp
    }
}
