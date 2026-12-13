package spinalhdl

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.bus.wishbone.Wishbone
import spinal.lib.bus.wishbone.WishboneConfig

case class Drp(lanes: Int = 1) extends Bundle with IMasterSlave {
  val rdy = Bits(lanes bits)
  val en = Bits(lanes bits)
  val we = Bits(lanes bits)
  val addr = UInt(10*lanes bits)
  val dout = Bits(16*lanes bits)
  val di = Bits(16*lanes bits)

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

  def connect(lane: Int, drp: Drp): Unit = {
    val slices = SlicesCount(lanes)
    this.rdy.subdivideIn(slices)(lane) <> drp.rdy
    this.en.subdivideIn(slices)(lane) <> drp.en
    this.we.subdivideIn(slices)(lane) <> drp.we
    this.addr.subdivideIn(slices)(lane) <> drp.addr
    this.dout.subdivideIn(slices)(lane) <> drp.dout
    this.di.subdivideIn(slices)(lane) <> drp.di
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
  io.drp.we(0) := io.wishbone.WE
  io.drp.en(0) := active.rise()

  io.wishbone.DAT_MISO := io.drp.dout
  io.wishbone.ACK := active && io.drp.rdy(0)
}
