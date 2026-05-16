package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class AlignmentLock() extends Component {
  val io = new Bundle {
    val raw = slave Flow (Block())
    val aligned = master Flow (Block())
    val locked = out port Bool()
    val lane = out port Reg(UInt(2 bits))
  }

  // We start with no lock
  val locked = Reg(Bool, False)
  io.locked := locked

  val marker = io.raw.payload.data(23 downto 0)
  val markerInv = io.raw.payload.data(55 downto 32)
  val isMarker = (
    (marker === B"24'x477690") ## (marker === B"24'xE6C4F0") ## (marker === B"24'x9B65C5") ## (marker === B"24'x3D79A2")
  )
  val firstMarker = Reg(Bits(24 bits))

  val fsm = new StateMachine {
    val numInvalid = Reg(UInt(2 bits))
    val counter = Reg(UInt(14 bits))

    io.aligned.setIdle()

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
        when(io.raw.fire && (markerInv === ~marker) && isMarker.orR) {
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
        when (!io.raw.fire) {
          // Pass
        } elsewhen (counter === U(16383)) {
          // We should have the second alignment marker now
          when((markerInv === ~marker) && (marker === firstMarker)) {
            // Second marker matches the first one, we have a lock
            locked := True
            io.lane := OHToUInt(isMarker)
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
        when (!io.raw.fire) {
          // Pass
        } elsewhen (counter === U(16383)) {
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
          io.aligned.push(io.raw.payload)
          counter := counter + 1
        }
      }
    }
  }
}

case class Aligner() extends Component {
  val io = new Bundle {}

  val fifo = StreamFifoCC
}
