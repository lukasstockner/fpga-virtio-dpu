package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import java.nio.Buffer
import scala.tools.nsc.doc.Index

case class AlignedLane() extends Bundle with IMasterSlave {
  val flow = Flow (Block())
  val locked = Bool()
  val number = Bits(4 bits)  // One-hot encoding
  val firstBlock = Bool()
  override def asMaster(): Unit = {
    out(locked, number, firstBlock)
    master(flow)
  }
}

case class MarkerLock(spacing: Int) extends Component {
  val io = new Bundle {
    val input = slave Flow (Block())
    val output = master(AlignedLane())
  }

  // We start with no lock
  val locked = Reg(Bool, False)
  io.output.locked := locked
  val laneNumber = Reg(Bits(4 bits))
  io.output.number := laneNumber

  val marker = io.input.payload.data(23 downto 0)
  val markerInv = io.input.payload.data(55 downto 32)
  val isMarker = (
    (marker === B"24'x3D79A2") ## (marker === B"24'x9B65C5") ## (marker === B"24'xE6C4F0") ## (marker === B"24'x477690")
  )
  val firstMarker = Reg(Bits(24 bits))

  val fsm = new StateMachine {
    val numInvalid = Reg(UInt(2 bits))
    val counter = Reg(UInt(14 bits))
    assert((1 << 14) > spacing)

    io.output.flow.setIdle()
    io.output.firstBlock := False

    val stateInit = new State with EntryPoint {
      whenIsActive {
        goto(stateStartLock)
      }
    }
    val stateStartLock: State = new State {
      // (re)start alignment lock: Reset counters, proceed to test headers
      onEntry {
        locked := False
      }
      whenIsActive {
        numInvalid := U(0)
        goto(stateWaitForFirst)
      }
    }
    val stateWaitForFirst = new State {
      whenIsActive {
        when(io.input.fire && (markerInv === ~marker) && isMarker.orR) {
          // Valid header detected, remember it and wait for the next one
          firstMarker := marker
          goto(stateWaitForSecond)
        }
      }
    }
    val stateWaitForSecond = new State {
      // Alignment marker: set counter to 0
      // 1st block: counter is 0, increment to 1
      // ...
      // 16383rd block: counter is 16382, increment to 16383
      // Alignment marker: counter is 16383
      // TODO: Use StateDelay
      onEntry {
        counter := 0
      }
      whenIsActive {
        when (!io.input.fire) {
          // Pass
        } elsewhen (counter === U(spacing)) {
          // We should have the second alignment marker now
          when((markerInv === ~marker) && (marker === firstMarker)) {
            // Second marker matches the first one, we have a lock
            locked := True
            laneNumber := isMarker
            goto(stateWaitForNext)
          } otherwise {
            // Invalid marker, try again
            goto(stateStartLock)
          }
        } otherwise {
          counter := counter + 1
        }
      }
    }
    val stateWaitForNext = new State {
      onEntry {
        counter := 0
      }
      whenIsActive {
        when (!io.input.fire) {
          // Pass
        } elsewhen (counter === U(spacing)) {
          // We should have the next alignment marker now
          counter := 0
          when((markerInv === ~marker) && (marker === firstMarker)) {
            // Got the expected marker, go for another round
            numInvalid := 0
          } otherwise {
            // Invalid marker
            when (numInvalid === U(3)) {
              // Too many invalid markers, restart alignment process
              goto(stateStartLock)
            } otherwise {
              // Keep going for now and hope we recover
              numInvalid := numInvalid + 1
            }
          }
        } otherwise {
          io.output.flow.push(io.input.payload)
          counter := counter + 1
          io.output.firstBlock := (counter === U(0))
        }
      }
    }
  }
}

case class Aligner(clocks: IndexedSeq[ClockDomain]) extends Component {
  val io = new Bundle {
    val lanes = Vec.fill(clocks.length)(slave(AlignedLane()))
    val output = master Stream(Vec.fill(clocks.length)(Block()))
    val locked = out port Bool()
    val overflow = out port Bool()
  }

  val outDomain = this.clockDomain

  // Checks whether all lanes are locked to an alignment marker
  val allLocked = BufferCC.withTag(io.lanes.map(_.locked).asBits.andR)
  // Checks whether the lanes are consistent (meaning, each has a different number's marker)
  val laneNums = io.lanes.map(lane => BufferCC.withTag(lane.number))
  val lanesConsistent = laneNums.reduce(_ | _).andR

  // When asserted, reset the FIFOs and wait.
  // When deasserted, start filling the FIFOs once firstBlock is received.
  // Must be held for several cycles to ensure it arrives in the other clock domain.
  val allReset = Reg(Bool())

  // TODO:
  // - Reset all FIFOs and firstBlock flags
  // - Wait for all lanes to be locked and consistent (no doubles), need to BufferCC this info
  // - Raise flag allowing lanes to start buffering on firstBlock
  // - Wait for first lane to report that it's buffering
  // - Start timer
  // - Wait >180ns (max allowed skew)
  // - Check if all lanes are buffering
  // - If not, restart
  // - If yes, start joining to 256b wide stream
  // - If any lock is lost, restart
  val lanes = io.lanes.zip(clocks).map({case (lane, clock) => 
    val reset = BufferCC.withTag(allReset)
    new ClockingArea(clock.copy(reset = clock.readResetWire | reset)) {
      assert(ClockDomain.current.config.resetKind == SYNC)

      // Each of these instantiates a full BRAM since we use a 66-bit port width,
      // so we have 512 entries available. We only really need 30ish (see below),
      // but might as well use them.
      val fifo = StreamFifoCC(Block(), 512, ClockDomain.current, outDomain)
      val overflow = Bool()
      val hadOverflow = Reg(Bool, False)

      // Start filling the FIFO at the first block following an alignment marker
      val haveFirstBlock = Reg(Bool(), False)
      when (lane.firstBlock) {
        haveFirstBlock := True
      }
      fifo.io.push << lane.flow.takeWhen(haveFirstBlock | lane.firstBlock).toStream(overflow)

      when (overflow) {
        hadOverflow := True
      }
    }
  }).toList

  // Checks whether we had an overflow at any point (since the last reset.
  io.overflow := lanes.map(lane => BufferCC.withTag(lane.hadOverflow)).asBits().orR

  // Checks whether each lane's FIFO is being filled (meaning it saw a first block)
  val laneIsBuffering = lanes.map(lane => BufferCC.withTag(lane.haveFirstBlock)).asBits()

  val fsm = new StateMachine {
    always {
      when (!allLocked) {
        forceGoto(stateInit)
      }
    }

    val stateInit: StateDelay = new StateDelay(4) with EntryPoint {
      // Clear FIFOs and firstBlock flag
      whenIsActive {
        allReset := True
      }
      // After 4 cycles, we should be good to go
      whenCompleted { goto(stateWaitForAlignment) }
    }
    val stateWaitForAlignment = new State {
      // Wait for all incoming lanes to be locked and consistent
      whenIsActive {
        when (allLocked & lanesConsistent) {
          goto(stateWaitForFirst)
        }
      }
    }
    val stateWaitForFirst = new State {
      // Signal the lanes to start filling FIFOs once they see firstBlock
      onEntry {
        allReset := False
      }
      // Wait for the first lane to see firstBlock
      whenIsActive {
        when (laneIsBuffering.orR) {
          goto(stateWaitForAll)
        }
      }
    }
    // Spec says that max skew is 180ns, which is about 28 cycles.
    // We run the output clock slightly higher to avoid needing to think about
    // idle deletion etc. (TODO: Do we? The alignment marker gap might be enough),
    // and we have plenty of space in the FIFOs, so give it 100 cycles just in case.
    val stateWaitForAll = new StateDelay(100) {
      // Once all lanes saw firstBlock, we're ready to stream out of the FIFOs
      whenIsActive {
        when (laneIsBuffering.andR) {
          goto(stateRunning)
        }
      }
      // On timeout, give up and restart
      whenCompleted {
        goto(stateInit)
      }
    }
    val stateRunning = new State {}
  }

  io.locked := fsm.isActive(fsm.stateRunning)

  // For each expected lane number, indicates whether each of the input lanes represents it
  val isLane = (0 until laneNums.length).map(i => laneNums.map(_(i)))
  // Shuffle and join the lane streams
  val joinedStream = StreamJoin.vec(lanes.map(_.fifo.io.pop))
  val shuffled = Vec.fill(laneNums.length)(Block())
  for ((outLane, i) <- shuffled.zipWithIndex) {
    outLane := joinedStream.payload(OHToUInt(isLane(i)))
  }
  val shuffledStream = joinedStream.translateWith(shuffled)
  // Don't attempt to read FIFOs when we're not in the running state
  io.output << shuffledStream.continueWhen(fsm.isActive(fsm.stateRunning))
}
