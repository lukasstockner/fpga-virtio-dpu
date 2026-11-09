package spinalhdl.nicport
import spinal.core._
import spinal.lib._

case class TXPacketInfo() extends Bundle {
  val length = UInt(14 bits)
  val end = UInt(9 bits)
}

case class TXPacketData() extends Bundle {
  // 16 bytes of packet data.
  val data = Bits(128 bits)
  // The length of the packet in bytes.
  val length = UInt(14 bits)
}

// Buffers one packet (optionally across clock domains) and widens the datapath
// from 128b to 256b.
case class TXPacketBuffer(inCd: ClockDomain, outCd: ClockDomain) extends Component {
  val io = new Bundle {
    val input = slave Stream(Fragment(TXPacketData()))
    val output = master Stream(Fragment(PacketData()))
  }
  // TODO: Allow streaming in the next packet while sending the previous one.

  // 16KiB => 512 entries (one full BRAM deep x 4 wide, assuming SDP mode)
  val mem = Mem(Bits(256 bits), 512)

  // Used to synchronize
  val send = new StreamCCByToggle(TXPacketInfo(), inCd, outCd, withInputWait=true)

  val push = new ClockingArea(inCd) {
    val pos = Reg(UInt(10 bits)) init U(0)

    val sending = Reg(Bool) init False setWhen io.input.lastFire clearWhen send.io.input.ready
    send.io.input.payload.length := io.input.payload.fragment.length
    send.io.input.payload.end := pos(9 downto 1)
    send.io.input.valid := io.input.lastFire

    io.input.ready := !sending
    when (io.input.fire) {
      val writeData = Mux(pos(0), io.input.payload.fragment.data ## B(0, 128 bits), B(0, 128 bits) ## io.input.payload.fragment.data)
      val writeMask = Mux(pos(0), B"2'b10", B"2'b01")
      mem.write(pos(9 downto 1), writeData, ConditionalContext.isTrue(), writeMask)
      pos := pos + 1
    }
    when (io.input.lastFire) (pos.clearAll())
  }

  val pop = new ClockingArea(outCd) {
    val pos = Reg(UInt(9 bits)) init U(0)
    val nextPos = CombInit(pos)
    pos := nextPos

    io.output.valid := send.io.output.valid
    io.output.payload.fragment.data := mem.readSync(nextPos, ConditionalContext.isTrue(), clockCrossing = true)
    io.output.payload.fragment.length := send.io.output.payload.length
    io.output.payload.fragment.good := True
    io.output.payload.last := pos === send.io.output.payload.end

    send.io.output.ready := io.output.lastFire
    when (io.output.fire) {
      nextPos := pos + 1
    }
    when (io.output.lastFire) (pos.clearAll())
  }
}