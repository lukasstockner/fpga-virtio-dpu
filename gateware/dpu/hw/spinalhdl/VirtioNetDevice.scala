package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint
import spinalhdl.nicport.PacketData
import spinalhdl.nicport.TXPacketData

case class VirtioNetDevice(queueBits: BitCount, reassemblyPosBits: BitCount) extends Component {
  assert(reassemblyPosBits.value >= 14)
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
    val msg_info_rsp = slave Stream(MessageInfo(reassemblyPosBits))

    val packets_rx = slave Stream(Fragment(PacketData()))
    val packets_tx = master Stream(Fragment(TXPacketData()))
  }

  io.msg_write.setIdle()
  io.msg_read_req.setIdle()
  io.msg_read_rsp.setBlocked()
  io.msg_complete.setIdle()
  io.msg_info_req.setIdle()
  io.msg_info_rsp.setBlocked()
  io.packets_rx.setBlocked()
  io.packets_tx.setIdle()

  val fsm = new StateMachine {
    val info = Reg(MessageInfo(reassemblyPosBits))
    val packetLen = Reg(UInt(14 bits))
    val init: State = new State with EntryPoint {
      whenIsActive {
        when (io.msg_queues_ready(0) && io.packets_rx.valid) {
          io.msg_info_req.push(U(0))
          io.msg_info_rsp.ready := True
          when(io.msg_info_rsp.fire) {
            info := io.msg_info_rsp.payload
            goto(rxHeader)
          }
        } elsewhen (io.msg_queues_ready(1) && io.packets_tx.ready) {
          io.msg_info_req.push(U(1))
          io.msg_info_rsp.ready := True
          when(io.msg_info_rsp.fire) {
            info := io.msg_info_rsp.payload
            goto(txReq)
          }
        }
      }
    }
    val rxHeader = new State {
      whenIsActive {
        // io.packets_rx.valid was checked before, sender can't take it back
        packetLen := io.packets_rx.payload.fragment.length
        io.msg_write.payload.fragment.queue := 0
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := U(0)
        io.msg_write.payload.fragment.length := U(12)
        io.msg_write.payload.fragment.data := B"128'x000100000000000000000000" // num_buffers=1, others=0
        io.msg_write.payload.last := True
        io.msg_write.valid := True
        when (io.msg_write.lastFire) {
          goto(rxDataL)
        }
      }
    }
    val rxDataL: State = new State {
      whenIsActive {
        // TODO: io.packets_rx.valid must remain asserted, check that it is
        io.msg_write.payload.fragment.queue := 0
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := U(12)
        io.msg_write.payload.fragment.length := packetLen.resized
        io.msg_write.payload.fragment.data := io.packets_rx.payload.fragment.data(127 downto 0)
        io.msg_write.valid := io.packets_rx.valid

        // This is the last 128b fragment if the we're on the last 256b fragment and the tail is betwen 1-16 bytes long.
        when (io.packets_rx.payload.last && packetLen(4 downto 0) > U(0) && packetLen(4 downto 0) <= U(16)) {
          io.msg_write.payload.last := True
          io.packets_rx.ready := io.msg_write.ready
          when (io.msg_write.fire) {
            goto(rxComplete)
          }
        } otherwise {
          io.msg_write.payload.last := False
          io.packets_rx.ready := False
          when (io.msg_write.fire) {
            goto(rxDataH)
          }
        }
      }
    }
    val rxDataH = new State {
      whenIsActive {
        // TODO: io.packets_rx.valid must remain asserted, check that it is
        io.msg_write.payload.fragment.queue := 0
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := U(12)
        io.msg_write.payload.fragment.length := packetLen.resized
        io.msg_write.payload.fragment.data := io.packets_rx.payload.fragment.data(255 downto 128)
        io.msg_write.payload.last := io.packets_rx.payload.last
        io.msg_write.valid := io.packets_rx.valid
        io.packets_rx.ready := io.msg_write.ready

        when (io.msg_write.fire) {
          when (io.packets_rx.payload.last) {
            goto(rxComplete)
          } otherwise {
            goto(rxDataL)
          }
        }
      }
    }
    val txReq = new State {
      whenIsActive {
        io.msg_read_req.payload.slot := info.readSlot
        io.msg_read_req.payload.pos := U(0)
        // Round up to 16B (fragment length), divide by 16, then subtract 1 because end is inclusive
        io.msg_read_req.payload.end := (info.readLen - U(1))(reassemblyPosBits.value-1 downto 4)
        io.msg_read_req.valid := True
        when (io.msg_read_req.fire) {
          goto(txData)
        }
      }
    }
    val txData = new State {
      whenIsActive {
        // TODO: io.packets_tx.valid must remain asserted, check that it is
        io.packets_tx.payload.fragment.length := (info.readLen - U(12)).resized
        io.packets_tx.payload.fragment.data := io.msg_read_rsp.payload.fragment
        io.packets_tx.payload.last := io.msg_read_rsp.payload.last
        io.packets_tx.valid := io.msg_read_rsp.valid
        io.msg_read_rsp.ready := io.packets_tx.ready
        when (io.packets_tx.lastFire) {
          goto(txComplete)
        }
      }
    }
    val rxComplete = new State {
      whenIsActive {
        io.msg_complete.payload := info.toCompletion(U(0, queueBits), (packetLen + U(12)).resized)
        io.msg_complete.valid := True
        when (io.msg_complete.fire) {
          goto (init)
        }
      }
    }
    val txComplete = new State {
      whenIsActive {
        io.msg_complete.payload := info.toCompletion(U(1), U(0))
        io.msg_complete.valid := True
        when (io.msg_complete.fire) {
          goto (init)
        }
      }
    }
  }
}
