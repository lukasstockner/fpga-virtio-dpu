package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class BlackHoleDevice(s: Settings, serveQueue: Int) extends Component {
  val io = new Bundle {
    val queue_ready = in port Bits(s.numQueues bits)
    val complete_cmd = master Stream (MessageCompleteCmd(s))

    // Channel to read message data
    val read_req = master Stream (MessageReadReq(s))
    val read_rsp = slave Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val write_cmd = master Stream(Fragment(MessageWriteCmd(s)))

    // Channel to resolve queue numbers to message info
    val message_req = master Flow(UInt(s.queueBits))
    val message_rsp = slave Flow(MessageInfo(s))
  }

  io.write_cmd.setIdle()
  io.read_req.setIdle()
  io.read_rsp.setBlocked()
  io.complete_cmd.setIdle()
  io.message_req.setIdle()

  val fsm = new StateMachine {
    val info = Reg(MessageInfo(s))
    val init: State = new State with EntryPoint {
      whenIsActive {
        when (io.queue_ready(serveQueue)) {
          io.message_req.push(U(serveQueue))
          when(io.message_rsp.fire) {
            info := io.message_rsp.payload
            goto(complete)
          }
        }
      }
    }
    val complete = new State {
      whenIsActive {
        io.complete_cmd.payload := info.toCompletion(U(serveQueue), U(0))
        io.complete_cmd.valid := True
        when (io.complete_cmd.fire) {
          goto (init)
        }
      }
    }
  }
}
