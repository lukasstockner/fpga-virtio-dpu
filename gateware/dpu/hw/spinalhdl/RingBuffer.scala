package loopback

import spinal.core._
import spinal.lib._

case class Wishbone(adr_width: Int, data_width: Int)
    extends Bundle
    with IMasterSlave {
  assert(data_width % 8 == 0)
  val cyc = Bool()
  val stb = Bool()
  val we = Bool()
  val adr = UInt(adr_width bits)
  val sel = Bits(data_width / 8 bits)
  val dat_w = Bits(data_width bits)

  val ack = Bool()
  val dat_r = Bits(data_width bits)

  override def asMaster(): Unit = {
    out(cyc, sel, we, adr, stb, dat_w)
    in(ack, dat_r)
  }
}

case class RingBufferInterface() extends Bundle {
  // 32-bit data width, therefore 30-bit address - last 2 bits are implicitly zero
  val wishbone = slave(Wishbone(30, 32))

  // Resets write pointer to zero.
  // User must also set startPointer to zero.
  val clear = in port Bool()

  // The start of the valid range (inclusive)
  val start_pointer = in port UInt(32 bits)
  // The end of the valid range (exclusive)
  val end_pointer = out port UInt(32 bits)
}

case class RingBuffer[T <: Data](
    val dataType: HardType[T],
    val slotWords: Int,
    val depth: Int
) extends Component {
  // Depth must be a power of 2
  assert((depth & (depth - 1)) == 0)
  // Slot width must be power of 2
  assert((slotWords & (slotWords - 1)) == 0)
  // Slot width must fit data
  assert(32 * slotWords >= dataType.getBitsWidth)

  val depthWords = slotWords * depth

  // Indices go from 0..depth
  val indexWidth = BigInt(depth - 1).bitLength
  // Indexing into each slot goes from 0..slotWords
  val dataWordWidth = BigInt(slotWords - 1).bitLength
  // Memory addresses go from 0..depthWords
  val memoryAddressWidth = indexWidth + dataWordWidth

  val io = new Bundle {
    val push = slave(Stream(dataType))

    val iface = RingBufferInterface()
  }

  val memory = Mem(dataType, depth)

  val startPointer = io.iface.start_pointer
  val endPointer = Reg(UInt(32 bits), U(0))
  io.iface.end_pointer := endPointer

  val startIndex = startPointer(indexWidth - 1 downto 0)
  val endIndex = endPointer(indexWidth - 1 downto 0)

  // Pointer wraparound logic
  val empty = startPointer === endPointer
  val full = (startIndex === endIndex) && !empty

  // Stream into the memory if we have space
  io.push.ready := !full
  when(io.push.fire) {
    memory.write(endIndex, io.push.payload)
    // Intentional wraparound at 0xffffffff
    endPointer := endPointer + 1
  }

  // Wishbone bus reads from memory
  val wishbone = io.iface.wishbone
  val readIndex = wishbone.adr(memoryAddressWidth - 1 downto dataWordWidth)
  val readWord = wishbone.adr(dataWordWidth - 1 downto 0)
  val readData = memory.readSync(readIndex)
  val readBits = readData.asBits.resize(slotWords * 32)
  val readWords = readBits.subdivideIn(32 bits, strict = true)
  wishbone.dat_r := readWords(readWord)
  // We are always ready to read
  wishbone.ack := (wishbone.cyc && wishbone.stb).setAsReg()
  // TODO: Respect sel? Refuse ack on write?

  // Clear when requested
  when(io.iface.clear) {
    endPointer := U(0)
  }
}

case class RingBufferCC[T <: Data](
    val dataType: HardType[T],
    val slotWords: Int,
    val depth: Int,
    val pushClock: ClockDomain,
    val busClock: ClockDomain
) extends Component {
  // Depth must be a power of 2
  assert((depth & (depth - 1)) == 0)
  // Slot width must be power of 2
  assert((slotWords & (slotWords - 1)) == 0)
  // Slot width must fit data
  assert(32 * slotWords >= dataType.getBitsWidth)

  val depthWords = slotWords * depth

  // Indices go from 0..depth
  val indexWidth = BigInt(depth - 1).bitLength
  // Indexing into each slot goes from 0..slotWords
  val dataWordWidth = BigInt(slotWords - 1).bitLength
  // Memory addresses go from 0..depthWords
  val memoryAddressWidth = indexWidth + dataWordWidth

  val io = new Bundle {
    // Push clock domain
    val push = slave(Stream(dataType))

    // Bus clock domain
    val iface = RingBufferInterface()
  }

  val memory = Mem(dataType, depth)

  case class PointerUpdate() extends Bundle {
    val pointer = UInt(32 bits)
    val clear = Bool()
  }

  val startPointerBridge = new StreamCCByToggle(dataType = PointerUpdate(), inputClock = busClock, outputClock = pushClock, withOutputBufferedReset = false)
  val endPointerBridge = new StreamCCByToggle(dataType = PointerUpdate(), inputClock = pushClock, outputClock = busClock, withOutputBufferedReset = false)

  val pushCC = new ClockingArea(pushClock) {
    val endPointer = Reg(UInt(32 bits), U(0))
    val startPointer = Reg(UInt(32 bits), U(0))

    // Whether we still need to inform the bus side about the completion of the clear
    val pendingClearUpdate = Reg(Bool(), init = True)

    // Inform the bus side about the current write pointer and whether we completed the clear
    endPointerBridge.io.input.payload.pointer := endPointer
    endPointerBridge.io.input.payload.clear := pendingClearUpdate
    endPointerBridge.io.input.valid := True
    when (endPointerBridge.io.input.fire) {
      pendingClearUpdate := False
    }

    startPointerBridge.io.output.ready := True
    when (startPointerBridge.io.output.fire) {
      // Update start pointer
      startPointer := startPointerBridge.io.output.payload.pointer
      // If we're told to clear, do so and acknowkedge back
      when (startPointerBridge.io.output.payload.clear) {
        startPointer := U(0)
        endPointer := U(0)
        pendingClearUpdate := True
      }
    }

    val startIndex = startPointer(indexWidth - 1 downto 0)
    val endIndex = endPointer(indexWidth - 1 downto 0)

    // Pointer wraparound logic
    val empty = startPointer === endPointer
    val full = (startIndex === endIndex) && !empty

    // Stream into the memory if we have space
    io.push.ready := !full
    when(io.push.fire) {
        memory.write(endIndex, io.push.payload)
        // Intentional wraparound at 0xffffffff
        endPointer := endPointer + 1
    }
  }

  val busCC = new ClockingArea(busClock) {
    val startPointer = io.iface.start_pointer
    val endPointer = Reg(UInt(32 bits), U(0))
    io.iface.end_pointer := endPointer

    // Wishbone bus reads from memory
    val wishbone = io.iface.wishbone
    val readIndex = wishbone.adr(memoryAddressWidth - 1 downto dataWordWidth)
    val readWord = wishbone.adr(dataWordWidth - 1 downto 0)
    val readData = memory.readSync(readIndex, clockCrossing = true)
    val readBits = readData.asBits.resize(slotWords * 32)
    val readWords = readBits.subdivideIn(32 bits, strict = true)
    wishbone.dat_r := readWords(readWord)
    // We are always ready to read
    wishbone.ack := (wishbone.cyc && wishbone.stb).setAsReg()
    // TODO: Respect sel? Refuse ack on write?

    // Whether we still need to inform the push side about a clear
    val pendingClearUpdate = Reg(Bool(), init = True)
    // Whether we still wait for an ack of the clear
    val pendingClearAck = Reg(Bool(), init = True)

    // Clear requested => reset bus-visible end pointer, inform push side, wait for ack
    when (io.iface.clear) {
      pendingClearUpdate := True
      pendingClearAck := True
      endPointer := 0
    }

    // Keep informing push side about the start pointer, and whether we want a clear
    startPointerBridge.io.input.payload.pointer := startPointer
    startPointerBridge.io.input.payload.clear := pendingClearUpdate
    startPointerBridge.io.input.valid := True
    when (startPointerBridge.io.input.fire) {
      // Signal was sent
      pendingClearUpdate := False
    }

    endPointerBridge.io.output.ready := True
    when (endPointerBridge.io.output.fire) {
      // When we're waiting for a clear ack, ignore end pointer updates until we get it
      when (pendingClearAck) {
        when (endPointerBridge.io.output.payload.clear) {
          // Clear was completed, start accepting end pointer updates again
          pendingClearAck := False
        }
      } otherwise {
        // Update end pointer
        endPointer := endPointerBridge.io.output.payload.pointer
      }
    }
  }
}

/* TODO update based on RingBuffer, or delete I guess
   case class SmartRingBuffer[T <: Data](val dataType: HardType[T], val slotWords: Int, val depth: Int) extends Component {
       // Must be power of 2
       assert((slotWords & (slotWords - 1)) == 0)
       assert(32*slotWords >= dataType.getBitsWidth)

       val depthWords = slotWords * depth

       val pointerWidth = BigInt(depth - 1).bitLength
       val dataWordWidth = BigInt(slotWords - 1).bitLength
       val memoryAddressWidth = pointerWidth + dataWordWidth

       val io = new Bundle {
           val push = slave(Stream(dataType))

           val pop = slave(Wishbone(30, 32))

           val clear = in port Bool()

           // The start of the valid range (inclusive)
           val readPointer = out port Reg(UInt(pointerWidth bits), U(0))
           // The end of the valid range (exclusive)
           val writePointer = out port Reg(UInt(pointerWidth bits), U(0))

           val setReadPointer = slave(Flow(UInt(pointerWidth bits)))
       }

       val memory = Mem(dataType, depth)

       val nextWritePointer = UInt(pointerWidth bits)
       when (io.writePointer === depth-1) {
           nextWritePointer := 0
       } otherwise {
           nextWritePointer := io.writePointer + 1
       }
       val full = nextWritePointer === io.readPointer

       // Stream into the memory if we have space
       io.push.ready := !full
       when (io.push.fire) {
           memory.write(io.writePointer, io.push.payload)
           io.writePointer := nextWritePointer
       }

       // Read out of the memory
       // TODO: Maybe mask invalid reads (to empty slots)?
       val adr = io.pop.adr.resize(memoryAddressWidth)
       val slot = adr >> dataWordWidth
       val word = adr(dataWordWidth-1 downto 0)
       io.pop.dat_r := memory.readSync(slot).asBits.resize(dataWords*32).subdivideIn(32 bits, strict=true)(word)
       io.pop.ack := io.pop.cyc && io.pop.stb

       // Advance read pointer if requested.
       // Don't allow read pointer to move ahead of write pointer.
       // Due to the circular nature, it might already be "behind" numerically.
       // For that case, we can pretend that the buffer is twice as long, and if read>write to begin with, replace `write` with `write+depth`.
       // In the end, wrap back down.
       // If depth is a power of 2, hopefully all the arithmetic should be optimized away.

       // Unwrap the current write pointer
       val unwrapWrite = UInt(pointerWidth+1 bits)
       when (io.writePointer < io.readPointer) {
           // Write is one wrap ahead of read, adjust for that
           unwrapWrite := io.writePointer + depth
       } otherwise {
           unwrapWrite := io.writePointer.expand
       }

       // Unwrap the new read pointer
       val unwrapSetRead = UInt(pointerWidth+1 bits)
       when (io.setReadPointer.payload < io.readPointer) {
           // New read pointer is one wrap ahead of the old one, adjust for that
           unwrapSetRead := io.setReadPointer.payload + depth
       } otherwise {
           unwrapSetRead := io.setReadPointer.payload.expand
       }

       // Clamp the new read pointer
       val unwrapNewRead = UInt(pointerWidth+1 bits)
       when (unwrapSetRead > unwrapWrite) {
           unwrapNewRead := unwrapWrite
       } otherwise {
           unwrapNewRead := unwrapSetRead
       }

       // Wrap the new read pointer
       val wrapNewRead = UInt(pointerWidth bits)
       when (unwrapNewRead >= depth) {
           wrapNewRead := (unwrapNewRead - depth).resize(pointerWidth bits)
       } otherwise {
           wrapNewRead := unwrapNewRead.resize(pointerWidth bits)
       }

       when (io.setReadPointer.fire) {
           io.readPointer := wrapNewRead
       }

       // Clear when requested
       when (io.clear) {
           io.readPointer := U(0)
           io.writePointer := U(0)
       }
   }
 */
