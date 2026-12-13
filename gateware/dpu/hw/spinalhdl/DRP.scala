package spinalhdl

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.bus.wishbone.Wishbone
import spinal.lib.bus.wishbone.WishboneConfig

case class Drp() extends Bundle with IMasterSlave {
  val rdy = Bool()
  val en = Bool()
  val we = Bool()
  val addr = UInt(10 bits)
  val dout = Bits(16 bits)
  val di = Bits(16 bits)

  dout.setPartialName("do")

  override def asMaster(): Unit = {
    out(en, we, addr, di)
    in(rdy, dout)
  }

  def setNames(directional: Boolean): Drp = {
    val prefix = this.getPartialName
    for (sig <- List(this.rdy, this.en, this.we, this.addr, this.dout, this.di)) {
      val suffix = if (!directional) "" else if (sig.isInput) "_in" else "_out"
      sig.setName(prefix + sig.getPartialName + suffix)
    }
    this
  }
}

case class DrpBridge() extends Component {
  val config = WishboneConfig(10, 16)
  val io = new Bundle {
    val wishbone = slave(new Wishbone(config))
    val drp = master(Drp())
  }

  val active = io.wishbone.CYC && io.wishbone.STB

  io.drp.addr := io.wishbone.ADR
  io.drp.di := io.wishbone.DAT_MOSI
  io.drp.we := io.wishbone.WE
  io.drp.en := active.rise()

  io.wishbone.DAT_MISO := io.drp.dout
  io.wishbone.ACK := active && io.drp.rdy
}
