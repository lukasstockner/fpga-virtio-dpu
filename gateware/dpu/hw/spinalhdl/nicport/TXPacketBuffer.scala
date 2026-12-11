package spinalhdl.nicport
import spinal.core._
import spinal.lib._

case class TXPacketInfo() extends Bundle {
  val length = UInt(14 bits)
  val lastFrag = UInt(9 bits)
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

  // 16KiB => 512 entries (one full BRAM deep x 4 wide, assuming SDP mode)
  val mem = Mem(Bits(256 bits), 512)

  // Signal available packets to the pop side
  val available = new StreamFifoCC(TXPacketInfo(), 4, inCd, outCd, withPopBufferedReset = true)

  val nextReadGray = Bits(9 bits)

  val push = new ClockingArea(inCd) {
    val pos = Reg(UInt(10 bits)) init U(0)
    val frags = Reg(UInt(10 bits)) init U(0)
    val nextReadSync = fromGray(BufferCC.withTag(nextReadGray))

    available.io.push.payload.length := io.input.payload.fragment.length
    available.io.push.payload.lastFrag := frags(9 downto 1)
    available.io.push.valid := io.input.lastFire

    // TODO: Instead of applying backpressure, consider just dropping
    // when the buffer overruns in the middle of a packet.
    io.input.ready := available.io.push.ready && (pos(9 downto 1) =/= (nextReadSync - 1))
    when (io.input.fire) {
      val writeData = io.input.payload.fragment.data #* 2
      val writeMask = Mux(pos(0), B"2'b10", B"2'b01")
      mem.write(pos(9 downto 1), writeData, ConditionalContext.isTrue(), writeMask)
      // Round up to next address on packet end
      when (io.input.lastFire && pos(0) === False) {
        pos := pos + 2
      } otherwise {
        pos := pos + 1
        frags := frags + 1
      }
    }
    when (available.io.push.fire) (frags.clearAll())
  }

  val pop = new ClockingArea(outCd.withBufferedResetFrom(inCd)) {
    val pos = Reg(UInt(9 bits)) init U(0)
    val nextPos = CombInit(pos)
    pos := nextPos

    val sent = Reg(UInt(9 bits)) init U(0)

    io.output.valid := available.io.pop.valid
    io.output.payload.fragment.data := mem.readSync(nextPos, ConditionalContext.isTrue(), clockCrossing = true)
    io.output.payload.fragment.length := available.io.pop.payload.length
    io.output.payload.fragment.good := True
    io.output.payload.last := sent === available.io.pop.payload.lastFrag


    available.io.pop.ready := io.output.lastFire
    when (io.output.fire) {
      nextPos := pos + 1
      sent := Mux(io.output.payload.last, U(0), sent + 1)
    }

    nextReadGray := toGray(pos)
  }
}