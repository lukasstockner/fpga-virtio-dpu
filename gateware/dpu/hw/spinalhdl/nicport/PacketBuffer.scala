package spinalhdl.nicport
import spinal.core._
import spinal.lib._

case class PacketBufferEntry(width: BitCount) extends Bundle {
  val numFullEntries = UInt(width) // Number of 32B entries, except for the last (usually partial) one
  val lastLength = UInt(5 bits) // Length of the last entry, in bytes
}

// Buffers packets (optionally across clock domains), drops bad packets
// and ensures the output stream will be continuous per packet.
case class PacketBuffer(inCd: ClockDomain, outCd: ClockDomain) extends Component {
  val io = new Bundle {
    val input = slave Flow(Fragment(PacketData()))
    val output = master Stream(Fragment(PacketData()))
  }

  val pushCd = inCd.withBufferedResetFrom(outCd)

  // 64KiB => 2048 entries
  val mem = Mem(Bits(256 bits), 2048)
  val packets = new StreamFifoCC(PacketBufferEntry(11 bits), 1024, pushCd, outCd)

  val readGray = Bits(11 bits)

  val push = new ClockingArea(pushCd) {
    val inReset = inCd(RegNext(False, True))

    val freeStart = Reg(UInt(11 bits)) init U(0) // inclusive
    val freeEnd = fromGray(BufferCC.withTag(readGray, B(0))) - U(1)
    val overflow = freeStart === freeEnd
    val curStart = Reg(UInt(11 bits))

    val dropPacket = Reg(Bool) clearWhen(io.input.isFirst) setWhen(overflow) setWhen(inReset)

    packets.io.push.setIdle()

    when (io.input.fire) {
      mem.write(freeStart, io.input.payload.fragment.data, ConditionalContext.isTrue())

      when (!overflow) {
        freeStart := freeStart + 1
      }

      when (io.input.isFirst) {
        curStart := freeStart
      }

      when (io.input.isLast) {
        when (dropPacket || overflow || !packets.io.push.ready || !io.input.payload.fragment.good) {
          // Drop packet (buffer overflow, queue is full or packet is bad)
          freeStart := curStart
        } otherwise {
          packets.io.push.valid := True
          packets.io.push.payload.numFullEntries := Mux(io.input.isFirst, U(0), freeStart - curStart)
          packets.io.push.payload.lastLength := io.input.payload.fragment.length(4 downto 0)
        }
      }
    }
  }

  val pop = new ClockingArea(outCd) {
    val output = Stream(Fragment(PacketData()))

    packets.io.pop.setBlocked()
    val info = packets.io.pop

    val readAddr = Reg(UInt(11 bits)) init U(0)
    val nextReadAddr = CombInit(readAddr)
    output.payload.fragment.data := mem.readSync(nextReadAddr, True, dontCare, true)
    output.payload.fragment.good := True
    // TODO: Handle excessive length (overflow)
    output.payload.fragment.length := (info.payload.numFullEntries << 5).resize(14 bits) + Mux(info.payload.lastLength === U(0), U(32), info.payload.lastLength.resize(6 bits))

    val readNum = Reg(UInt(11 bits)) init U(0)
    output.payload.last := readNum === info.payload.numFullEntries
    output.valid := info.valid

    when (output.fire) {
      nextReadAddr := readAddr + 1
      when (output.payload.last) {
        // Reset for next packet
        readNum := U(0)
        // Pop from packet queue
        info.ready := True
      } otherwise {
        readNum := readNum + 1
      }
    }

    readAddr := nextReadAddr
    readGray := toGray(readAddr)

    output >/> io.output
  }
}