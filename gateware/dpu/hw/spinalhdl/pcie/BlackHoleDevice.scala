package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class BlackHoleDevice(queueBits: BitCount, reassemblyPosBits: BitCount, serveQueue: Int) extends Component {
  val io = new Bundle {
    val msg_queues_ready = in port Bits(1 << queueBits.value bits)
    val msg_complete = master Stream (MessageCompleteReq(queueBits))

    // Channel to read message data
    val msg_read_req = master Stream (MessageReadReq(reassemblyPosBits))
    val msg_read_rsp = slave Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val msg_write = master Stream(Fragment(MessageWriteReq(queueBits)))

    // Channel to resolve queue numbers to message info
    val msg_info_req = master Flow(UInt(queueBits))
    val msg_info_rsp = slave Flow(MessageInfo(reassemblyPosBits))
  }

  io.msg_write.setIdle()
  io.msg_read_req.setIdle()
  io.msg_read_rsp.setBlocked()
  io.msg_complete.setIdle()
  io.msg_info_req.setIdle()

  val fsm = new StateMachine {
    val info = Reg(MessageInfo(reassemblyPosBits))
    val init: State = new State with EntryPoint {
      whenIsActive {
        when (io.msg_queues_ready(serveQueue)) {
          io.msg_info_req.push(U(serveQueue))
          when(io.msg_info_rsp.fire) {
            info := io.msg_info_rsp.payload
            goto(complete)
          }
        }
      }
    }
    val complete = new State {
      whenIsActive {
        io.msg_complete.payload := info.toCompletion(U(serveQueue), U(0))
        io.msg_complete.valid := True
        when (io.msg_complete.fire) {
          goto (init)
        }
      }
    }
  }
}
