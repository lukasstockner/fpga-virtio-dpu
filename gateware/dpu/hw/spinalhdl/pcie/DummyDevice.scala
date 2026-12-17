package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class DummyDevice(s: Settings) extends Component {
  val io = new Bundle {
    val queue_ready = in port Bits(s.numQueues bits)
    val complete_cmd = master Stream (MessageCompleteCmd(s))

    // Channel to read message data
    val read_req = master Stream (MessageReadReq(s))
    val read_rsp = slave Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val write_cmd = master Stream(Fragment(MessageWriteCmd(s)))

    // Channel to resolve queue numbers to message info
    val message_req = master Stream(UInt(s.queueBits))
    val message_rsp = slave Stream(MessageInfo(s))
  }

  io.write_cmd.setIdle()
  io.read_req.setIdle()
  io.read_rsp.setBlocked()
  io.complete_cmd.setIdle()
  io.message_req.setIdle()
  io.message_rsp.setBlocked()

  val fsm = new StateMachine {
    val queue = Reg(UInt(s.queueBits))
    val info = Reg(MessageInfo(s))
    val init: State = new State with EntryPoint {
      whenIsActive {
        when (io.queue_ready.orR) {
          val next = OHToUInt(OHMasking.first(io.queue_ready))
          queue := next
          io.message_req.valid := True
          io.message_req.payload := next
          when (io.message_req.fire) {
            goto(waitForInfo)
          }
        }
      }
    }
    val waitForInfo = new State {
      whenIsActive {
        io.message_rsp.ready := True
        when(io.message_rsp.fire) {
          info := io.message_rsp.payload
          when (!io.message_rsp.valid) {
            goto(init)
          } elsewhen (io.message_rsp.payload.readLen > 0 && io.message_rsp.payload.writeLen > 0) {
            goto(startRead)
          } elsewhen (io.message_rsp.payload.writeLen > 0) {
            goto(write)
          } otherwise {
            goto(complete)
          }
        }
      }
    }
    val copyLen = Reg(UInt(32 bits))
    val startRead = new State {
      whenIsActive {
        val smallerLen = Mux(info.writeLen > info.readLen, info.readLen, info.writeLen)
        copyLen := smallerLen.resize(32 bits)
        io.read_req.payload.slot := info.readSlot
        io.read_req.payload.pos := U(0)
        io.read_req.payload.end := ((smallerLen-1) >> 4).resized
        io.read_req.valid := True
        when (io.read_req.fire) {
          goto(stream)
        }
      }
    }
    val stream = new State {
      whenIsActive {
        io.write_cmd.payload.fragment.queue := queue
        io.write_cmd.payload.fragment.slot := info.messageSlot
        io.write_cmd.payload.fragment.pos := U(0)
        io.write_cmd.payload.fragment.length := copyLen
        io.write_cmd.payload.fragment.data := io.read_rsp.payload.fragment
        io.write_cmd.payload.last := io.read_rsp.payload.last
        io.write_cmd.valid := io.read_rsp.valid
        io.read_rsp.ready := io.write_cmd.ready
        when (io.write_cmd.lastFire) {
          when (info.writeLen > info.readLen) {
            goto(write)
          } otherwise {
            goto(complete)
          }
        }
      }
    }
    val writePos = Reg(UInt(32 bits))
    val write = new State {
      onEntry {
        writePos := copyLen
      }
      whenIsActive {
        io.write_cmd.payload.fragment.queue := queue
        io.write_cmd.payload.fragment.slot := info.messageSlot
        io.write_cmd.payload.fragment.pos := copyLen
        io.write_cmd.payload.fragment.length := (info.writeLen - copyLen)
        io.write_cmd.payload.fragment.data := (writePos + 12) ## (writePos + 8) ## (writePos + 4) ## writePos
        io.write_cmd.payload.last := (writePos + 16) >= info.writeLen
        io.write_cmd.valid := True
        when (io.write_cmd.fire) {
          writePos := writePos + 16
        }
        when (io.write_cmd.lastFire) {
          goto(complete)
        }
      }
    }
    val complete = new State {
      whenIsActive {
        
        io.complete_cmd.payload := info.toCompletion(queue, info.writeLen)
        io.complete_cmd.valid := True
        when (io.complete_cmd.fire) {
          goto (init)
        }
      }
    }
  }
}
