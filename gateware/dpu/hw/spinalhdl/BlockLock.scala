
package loopback

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class BlockLock() extends Component {
  val io = new Bundle {
    val running = in port Bool()
    val header = in port Bits(2 bits)
    val do_slip = out port Bool()
    val locked = out port Bool()

    val status_lock = out port Bool()
    val status_locked_for = out port UInt(48 bits)
    val status_unlocked_for = out port UInt(48 bits)
  }

  // We start with no lock
  val locked = Reg(Bool, False)
  io.locked := locked

  val doSlip = Reg(Bool, False)
  io.do_slip := doSlip

  val lockedFor = Reg(UInt(48 bits))
  when (locked) {
    lockedFor := lockedFor + 1
  }
  val unlockedFor = Reg(UInt(48 bits))
  when (!locked) {
    unlockedFor := unlockedFor + 1
  }

  val fsm = new StateMachine {
    val numHeaders = Reg(UInt(7 bits))
    val numInvalidHeaders = Reg(UInt(5 bits))

    always {
      when (!io.running) {
        forceGoto(stateInit)
      }
    }

    val stateInit = new State with EntryPoint {
      whenIsActive {
        locked := False
        doSlip := False
        lockedFor := U(0)
        unlockedFor := U(0)
        goto(stateResetCnt)
      }
    }
    val stateResetCnt = new State {
      // Reset counters, proceed to test headers
      whenIsActive {
        numHeaders := U(0)
        numInvalidHeaders := U(0)
        goto(stateTestHeader)
      }
    }
    val stateTestHeader: State = new State {
      // Test the current header, we have one every clock
      whenIsActive {
        when (io.header(0) =/= io.header(1)) {
          goto(stateValidHeader)
        } otherwise {
          goto(stateInvalidHeader)
        }
      }
    }
    val stateValidHeader = new State {
      // We have a valid header.
      whenIsActive {
        when (numHeaders === U(63)) {
          // We counted enough headers.
          when (numInvalidHeaders === U(0)) {
            // No invalid headers, we have lock.
            when (!locked) {
              lockedFor := 0
            }
            locked := True
          }
          // Start over with counting.
          goto(stateResetCnt)
        } otherwise {
          // Keep counting.
          numHeaders := numHeaders + 1
          goto(stateTestHeader)
        }
      }
    }
    val stateInvalidHeader = new State {
      // We have an invalid header.
      whenIsActive {
        when (numInvalidHeaders === U(15) || !locked) {
          // If we either saw a multiple invalid headers, or didn't have lock to begin with, slip.
          goto(stateSlip)
        } elsewhen (numHeaders === U(63)) {
          // We counted enough headers, start over.
          goto(stateResetCnt)
        } otherwise {
          // Keep counting.
          numHeaders := numHeaders + 1
          numInvalidHeaders := numInvalidHeaders + 1
          goto(stateTestHeader)
        }
      }
    }
    val stateSlip = new StateDelay(2) {
      // We are making the transceiver slip by one bit.
      // To do so, we assert do_slip for one cycle
      // and then wait 2 cycles to stabilize (unsure if needed).
      onEntry {
        when (locked) {
          unlockedFor := 0
        }
        locked := False
        doSlip := True
      }
      whenIsActive {
        doSlip := False
      }
      whenCompleted {
        goto(stateResetCnt)
      }
    }
  }

  io.status_lock := locked
  io.status_locked_for := lockedFor
  io.status_unlocked_for := unlockedFor

  noIoPrefix()
}
