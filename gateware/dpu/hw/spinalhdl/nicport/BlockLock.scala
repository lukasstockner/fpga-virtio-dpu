
package spinalhdl.nicport

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.eda.xilinx.TimingExtractorXdc
import spinal.lib.eda.TimingExtractor

case class BlockLock() extends Component {
  val io = new Bundle {
    val raw = slave Flow(Block())
    val do_slip = out port Bool()
    val blocks = master Flow(Block())
  }

  // We start with no lock
  val locked = Reg(Bool, False)
  io.raw.takeWhen(locked) >> io.blocks

  val doSlip = Reg(Bool, False)
  io.do_slip := doSlip

  val fsm = new StateMachine {
    val numHeaders = Reg(UInt(7 bits))
    val numInvalidHeaders = Reg(UInt(5 bits))

    always {
      when (!io.raw.valid) {
        forceGoto(stateInit)
      }
    }

    val stateInit = new State with EntryPoint {
      whenIsActive {
        locked := False
        doSlip := False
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
        when (io.raw.payload.header(0) =/= io.raw.payload.header(1)) {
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
}
