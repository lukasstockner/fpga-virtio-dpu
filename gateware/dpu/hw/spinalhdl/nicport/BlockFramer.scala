package spinalhdl.nicport
import spinal.core._
import spinal.lib._

case class PacketEntry() extends Bundle {
  val startIdx = UInt(10 bits)
  val startPos = UInt(2 bits)
  val endIdx = UInt(10 bits)
  val endPos = UInt(2 bits)
  val endBytes = UInt(3 bits)
}

case class PacketData() extends Bundle {
  // 32 bytes of packet data.
  val data = Bits(256 bits)
  // The length of the packet in bytes.
  val length = UInt(14 bits)
  // Whether the packet is good or should be dropped.
  // Only valid in the last fragment.
  val good = Bool()
}

case class BlockFramer() extends Component {
  val io = new Bundle {
    val input = slave Flow (DecoderState4())
    // Packet data
    val output = master Flow(Fragment(PacketData()))
  }

  // 32KiB => a bit more than 3 jumbo packets
  val data = Mem(Bits(256 bits), 1024)

  val packets = StreamFifo(PacketEntry(), 512)  // min packet size is 512b => max 512 packets
  packets.io.push.setIdle()

  val freeStart = Reg(UInt(10 bits)) init U(0)  // First index that's not used by a committed packet
  val freeEnd = Reg(UInt(10 bits)) init U(1023)  // Last index that's not used by a committed packet
  val startIdx = Reg(UInt(10 bits))  // Index where the currently ongoing packet starts
  val startPos = Reg(UInt(2 bits))  // Position where the currently ongoing packet starts
  val currentIdx = Reg(UInt(10 bits))  // Index where the next data will be written

  when (io.input.fire) {
    val info = io.input.payload

    val writeIdx = UInt(10 bits)
    writeIdx := currentIdx

    val doWrite = Bool()
    doWrite := False

    // Handle ongoing packet
    when (info.startedInPacket) {
      when (info.abort || currentIdx === freeEnd) {
        // Abort, either due to error in blocks or overrun

        // Rewind to start of the packet we just aborted
        currentIdx := freeStart
        writeIdx := freeStart
      } elsewhen (info.terminate) {
        // TODO: Special case: Termination with zero bytes, could skip write
        // TODO: Check length, abort if <64B

        // Write the last data
        doWrite := True
        // Push packet into queue
        packets.io.push.payload.startIdx := startIdx
        packets.io.push.payload.startPos := startPos
        packets.io.push.payload.endIdx := writeIdx
        packets.io.push.payload.endPos := info.terminateLastBlockPos
        packets.io.push.payload.endBytes := info.terminateLastBlockBytes
        packets.io.push.valid := True
        // TODO ASSERT no packet queue overrun
        // Mark buffer space as used
        freeStart := currentIdx + 1
      } otherwise {
        // We're in the middle of a packet
        doWrite := True
      }
    }
    // Packets must be 512b min, so don't bother starting a packet if we're on the last free entry.
    when (info.start && writeIdx =/= freeEnd) {
      // TODO: Currently also writing start block, kind of pointless

      // Remember where the ongoing packet starts
      startIdx := writeIdx
      startPos := info.startFirstBlockPos
      // Write this data
      doWrite := True
    }

    // Write data if we have any
    when (doWrite) {
      data.write(writeIdx, info.data, ConditionalContext.isTrue())
      // Advance buffer, we only write if we're not on the last slot
      currentIdx := writeIdx + 1
      // TODO ASSERT no data overrun
    }
  }

  // Since the next block is the FCS, we want to stream out the data
  // such that the END of the packet is aligned with the bus.
  // The start of the packet is zero-padded, and we provide info
  // about the length of that padding.
  packets.io.pop.setBlocked()
  val output = Flow(Fragment(PacketData()))
  output.setIdle()
  io.output <-< output
  val outStream = new Area {
    val info = packets.io.pop.payload

    val inPacket = Reg(Bool()) init False
    val readIdx = Reg(UInt(10 bits))
    val endIdx = Reg(UInt(10 bits))

    val nextReadIdx = CombInit(info.startIdx)
    val readData = data.readSync(nextReadIdx)

    val packetLength = Reg(UInt(14 bits))
    output.payload.fragment.length := packetLength

    val alignReg = Reg(Bits(256 bits))
    val alignLen = Reg(UInt(5 bits)) // Amount of valid bytes in alignReg

    val delayedValid = RegNext(packets.io.pop.valid)

    when (!inPacket) {
      when (delayedValid) {

        // Intentionally wrapping unsigned subtraction
        val fullLanes = (info.endIdx - info.startIdx) - 1

        // TODO: Optimization: If startPos is 3, start reading from next index
        // (or write differently, see above).
        val startBlocks = U(3) - info.startPos // Excludes start block
        // TODO: Optimization if end of packet aligns
        val endBlocks = info.endPos // Only full blocks
        val endBytes = info.endBytes

        val startEndBytes = ((startBlocks +^ endBlocks) << 3) + endBytes
        // How many bytes we have in the last partial fragment.
        // Since we prefix-pad, that becomes the amount of data in the first fragment.
        //
        // May overflow (e.g. 3 blocks in start and end), but that's fine,
        // we only care about tail bytes here so mod 32 is implicit.
        val tailBytes = startEndBytes.resize(5 bits)
        // Amount of padding bytes in first fragment.
        val padBytes = Mux(tailBytes === U(0), U(0, 5 bits), (U(32) - tailBytes).resize(5 bits))
        output.payload.fragment.length := (fullLanes.resize(9 bits) << 5) + startEndBytes.resize(14 bits)
        packetLength := output.payload.fragment.length

        // How many bytes we get in this cycle's read.
        val readBytes = startBlocks << 3

        // Valid data in readData starts at 64*(info.startPos+1) bits.
        // We want it to start at 8*padBytes, so rotate.
        val rotatedData = readData.rotateRight(((info.startPos + 1) << 6) - (padBytes << 3))

        // The first fragment consists of three parts:
        // - Prefix padding (dont-care), length padBytes
        // - Data we just read (rotatedData), length readBytes
        // - Data that we need to read on the next cycle
        // Depending on how things align, we might have read more data
        // than we need for the second part, in which case we store the
        // remainder. Otherwise, we store what we have and wait for the
        // next cycle to complete the first fragment.
        // TODO: Ensure synthesis folds rotation together.
        when (tailBytes === 0) {
          // TODO: Optimize
          // We don't need any padding, but the read can't have produced
          // a full fragment (since it will have included the start block),
          // so store what we have and put it into the alignment register.

          alignReg := rotatedData
          alignLen := readBytes + padBytes // Include padding in the count
        } elsewhen (readBytes >= tailBytes) {
          // We have read enough data to send the first fragment.
          output.valid := True
          output.payload.last := False

          // Send out the data, receiver will mask it.
          output.payload.fragment.data := rotatedData
          // The remaining data that wraps around at the end is now at the start,
          // so put it into the alignment register.
          alignReg := rotatedData
          alignLen := readBytes - tailBytes
        } otherwise {
          // We don't have enough data, so store what we have.
          alignReg := rotatedData
          alignLen := readBytes + padBytes // Include padding in the count
        }
        readIdx := info.startIdx + 1
        nextReadIdx := info.startIdx + 1

        inPacket := True
        // TODO: Ugly...
        endIdx := Mux(endBlocks === 0 && endBytes === 0, info.endIdx - 1, info.endIdx)
        packets.io.pop.ready := True
      }
    } otherwise {
      output.valid := True
      output.payload.last := readIdx === endIdx
      output.payload.fragment.good := True

      val rotatedData = readData.rotateLeft(alignLen << 3)
      // Has bits set when alignReg contains valid data there.
      val alignRegMask = ~(B"256'xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff" |<< (alignLen << 3))
      output.payload.fragment.data := (alignReg & alignRegMask) | (rotatedData & ~alignRegMask)
      alignReg := rotatedData

      when (readIdx === endIdx) {
        inPacket := False
        freeEnd := endIdx-1 // Don't free the end fragment itself yet since it might be shared
      } otherwise {
        readIdx := readIdx + 1
        nextReadIdx := readIdx + 1
      }
    }
  }
}

case class BlockFramerDUT() extends Component {
  val io = new Bundle {
    val input = slave Flow (Vec.fill(4)(Block()))
    val output = master Stream(Fragment(PacketData()))
  }
  val decoder = BlockDecoder4()
  decoder.io.input << io.input
  val framer = BlockFramer()
  framer.io.input << decoder.io.output

  val popCd = ClockDomain.external("output")
  val buffer = PacketBuffer(ClockDomain.current, this.popCd)
  buffer.io.input << framer.io.output
  buffer.io.output >> io.output
}

object BlockFramerVerilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(BlockFramerDUT())
}
