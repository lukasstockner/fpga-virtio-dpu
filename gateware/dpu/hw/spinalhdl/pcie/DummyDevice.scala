package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class DummyDevice(queueBits: BitCount, reassemblyPosBits: BitCount) extends Component {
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
    val queue = Reg(UInt(queueBits))
    val info = Reg(MessageInfo(reassemblyPosBits))
    val init: State = new State with EntryPoint {
      whenIsActive {
        when (io.msg_queues_ready.orR) {
          val next = OHToUInt(OHMasking.first(io.msg_queues_ready))
          queue := next
          io.msg_info_req.push(next)
          when(io.msg_info_rsp.fire) {
            info := io.msg_info_rsp.payload
            when (io.msg_info_rsp.payload.readLen > 0 && io.msg_info_rsp.payload.writeLen > 0) {
              goto(startRead)
            } elsewhen (io.msg_info_rsp.payload.writeLen > 0) {
              goto(write)
            } otherwise {
              goto(complete)
            }
          }
        }
      }
    }
    val copyLen = Reg(UInt(32 bits))
    val startRead = new State {
      whenIsActive {
        val smallerLen = Mux(info.writeLen > info.readLen, info.readLen, info.writeLen)
        copyLen := smallerLen.resize(32 bits)
        io.msg_read_req.payload.slot := info.readSlot
        io.msg_read_req.payload.pos := U(0)
        io.msg_read_req.payload.end := (smallerLen-1)(4 until reassemblyPosBits.value)
        io.msg_read_req.valid := True
        when (io.msg_read_req.fire) {
          goto(stream)
        }
      }
    }
    val stream = new State {
      whenIsActive {
        io.msg_write.payload.fragment.queue := queue
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := U(0)
        io.msg_write.payload.fragment.length := copyLen
        io.msg_write.payload.fragment.data := io.msg_read_rsp.payload.fragment
        io.msg_write.payload.last := io.msg_read_rsp.payload.last
        io.msg_write.valid := io.msg_read_rsp.valid
        io.msg_read_rsp.ready := io.msg_write.ready
        when (io.msg_write.lastFire) {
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
        io.msg_write.payload.fragment.queue := queue
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := copyLen
        io.msg_write.payload.fragment.length := (info.writeLen - copyLen)
        io.msg_write.payload.fragment.data := (writePos + 12) ## (writePos + 8) ## (writePos + 4) ## writePos
        io.msg_write.payload.last := (writePos + 16) >= info.writeLen
        io.msg_write.valid := True
        when (io.msg_write.fire) {
          writePos := writePos + 16
        }
        when (io.msg_write.lastFire) {
          goto(complete)
        }
      }
    }
    val complete = new State {
      whenIsActive {
        io.msg_complete.payload.queue := queue
        io.msg_complete.payload.numDesc := info.numDesc
        io.msg_complete.payload.length := info.writeLen
        io.msg_complete.payload.id := info.id
        io.msg_complete.payload.pollerSlot := info.messageSlot
        io.msg_complete.payload.readSlot := info.readSlot
        io.msg_complete.payload.hasReadSlot := info.hasReadSlot
        io.msg_complete.valid := True
        when (io.msg_complete.fire) {
          goto (init)
        }
      }
    }
  }
}
