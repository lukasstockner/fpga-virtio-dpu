package spinalhdl

import spinalhdl.ip._
import spinalhdl.pcie._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint
import spinalhdl.nicport.PacketData
import spinalhdl.nicport.TXPacketData

case class VirtioNetDevice(pcieS: pcie.Settings) extends Component {
  assert(pcieS.readBufferLength >= 12 + 14 + 9216)
  val io = new Bundle {
    val msg_queues_ready = in port Bits(pcieS.numQueues bits)
    val msg_complete = master Stream (MessageCompleteReq(pcieS))

    // Channel to read message data
    val msg_read_req = master Stream (MessageReadReq(pcieS))
    val msg_read_rsp = slave Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val msg_write = master Stream(Fragment(MessageWriteReq(pcieS)))

    // Channel to resolve queue numbers to message info
    val msg_info_req = master Flow(UInt(pcieS.queueBits))
    val msg_info_rsp = slave Stream(MessageInfo(pcieS))

    val packets_rx = Vec.fill(3)(slave Stream(Fragment(PacketData())))
    val packets_tx = master Stream(Fragment(TXPacketData()))
  }

  io.msg_write.setIdle()
  io.msg_read_req.setIdle()
  io.msg_read_rsp.setBlocked()
  io.msg_complete.setIdle()
  io.msg_info_req.setIdle()
  io.msg_info_rsp.setBlocked()
  io.packets_tx.setIdle()

  val rx_arbiter = StreamArbiterFactory.roundRobin.fragmentLock.build(Fragment(PacketData()), 3)
  for (i <- 0 to 2) {
    rx_arbiter.io.inputs(i) << io.packets_rx(i).continueWhen(io.msg_queues_ready(2*i))
  }
  val packets_rx = rx_arbiter.io.output
  packets_rx.setBlocked()

  val tx_arbiter = StreamArbiterFactory.roundRobin.noLock.build((Bool), 3)
  for (i <- 0 to 2) {
    tx_arbiter.io.inputs(i).payload.assignDontCare()
    tx_arbiter.io.inputs(i).valid := io.msg_queues_ready(2*i+1) && io.packets_tx.ready
  }
  tx_arbiter.io.output.setBlocked()

  val fsm = new StateMachine {
    val info = Reg(MessageInfo(pcieS))
    val packetLen = Reg(UInt(14 bits))
    // Min packet size is 60B (without FCS), so including the 12B header, we need at least five 32B fragments.
    // For the packet to be valid, it must at least have a virtio-net and an L2 header (12B and 14B), so we must
    // have at least two real fragments, so the most padding fragments we might need are three.
    val packetPadFragments = Reg(UInt(2 bits))
    val func = Reg(UInt(pcieS.funcBits))
    val queue = Reg(UInt(pcieS.queueBits))
    val init: State = new State with EntryPoint {
      whenIsActive {
        when (rx_arbiter.io.output.valid) {
          func := rx_arbiter.io.chosen.resized
          queue := (rx_arbiter.io.chosen ## U"1'b0").asUInt.resized
          io.msg_info_req.push((rx_arbiter.io.chosen << 1).resized)
          io.msg_info_rsp.ready := True
          when(io.msg_info_rsp.fire) {
            info := io.msg_info_rsp.payload
            goto(rxHeader)
          }
        } elsewhen (tx_arbiter.io.output.valid) {
          func := tx_arbiter.io.chosen.resized
          queue := (tx_arbiter.io.chosen ## U"1'b1").asUInt.resized
          io.msg_info_req.push((tx_arbiter.io.chosen ## U"1'b1").asUInt.resized)
          io.msg_info_rsp.ready := True
          when(io.msg_info_rsp.fire) {
            tx_arbiter.io.output.ready := True
            info := io.msg_info_rsp.payload
            goto(txReq)
          }
        }
      }
    }
    val rxHeader = new State {
      whenIsActive {
        // io.packets_rx.valid was checked before, sender can't take it back
        packetLen := packets_rx.payload.fragment.length
        io.msg_write.payload.fragment.queue := queue
        io.msg_write.payload.fragment.func := func.resized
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
        io.msg_write.payload.fragment.queue := queue
        io.msg_write.payload.fragment.func := func.resized
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := U(12)
        io.msg_write.payload.fragment.length := packetLen.resized
        io.msg_write.payload.fragment.data := packets_rx.payload.fragment.data(127 downto 0)
        io.msg_write.valid := packets_rx.valid

        // This is the last 128b fragment if the we're on the last 256b fragment and the tail is betwen 1-16 bytes long.
        when (packets_rx.payload.last && packetLen(4 downto 0) > U(0) && packetLen(4 downto 0) <= U(16)) {
          io.msg_write.payload.last := True
          packets_rx.ready := io.msg_write.ready
          when (io.msg_write.fire) {
            goto(rxComplete)
          }
        } otherwise {
          io.msg_write.payload.last := False
          packets_rx.ready := False
          when (io.msg_write.fire) {
            goto(rxDataH)
          }
        }
      }
    }
    val rxDataH = new State {
      whenIsActive {
        // TODO: io.packets_rx.valid must remain asserted, check that it is
        io.msg_write.payload.fragment.queue := queue
        io.msg_write.payload.fragment.func := func.resized
        io.msg_write.payload.fragment.slot := info.messageSlot
        io.msg_write.payload.fragment.pos := U(12)
        io.msg_write.payload.fragment.length := packetLen.resized
        io.msg_write.payload.fragment.data := packets_rx.payload.fragment.data(255 downto 128)
        io.msg_write.payload.last := packets_rx.payload.last
        io.msg_write.valid := packets_rx.valid
        packets_rx.ready := io.msg_write.ready

        when (io.msg_write.fire) {
          when (packets_rx.payload.last) {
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
        io.msg_read_req.payload.end := (info.readLen - U(1))(pcieS.readBufferBits.value-1 downto 4)
        io.msg_read_req.valid := True
        when (io.msg_read_req.fire) {
          goto(txData)
        }
        // Packet must be at least 64B (incl. FCS), so pad if needed
        packetLen := (info.readLen - U(12)).max(U(60)).resized
        when (info.readLen > U(12 + 14 + 9216)) {
          // Too long (max is 12B virtio header + 14 Eth header + 9216 MTU), drop
          io.msg_read_req.valid := False
          goto(txComplete)
        } elsewhen (info.readLen < U(26)) {
          // Too short, drop
          io.msg_read_req.valid := False
          goto(txComplete)
        } elsewhen (info.readLen <= U(32)) {
          packetPadFragments := U(3)
        } elsewhen (info.readLen <= U(48)) {
          packetPadFragments := U(2)
        } elsewhen (info.readLen <= U(64)) {
          packetPadFragments := U(1)
        } otherwise {
          packetPadFragments := U(0)
        }
      }
    }
    val txData = new State {
      whenIsActive {
        // TODO: io.packets_tx.valid must remain asserted, check that it is
        io.packets_tx.payload.fragment.length := packetLen
        when (io.msg_read_rsp.payload.last && info.readLen(3 downto 0) =/= U(0)) {
          // Mask off the non-read bytes, since we might be padding the packet so they could
          // end up on the wire otherwise.
          val mask = Bits(128 bits).setAll() |<< (info.readLen(3 downto 0) << 3)
          io.packets_tx.payload.fragment.data := io.msg_read_rsp.payload.fragment & ~mask
        } otherwise {
          io.packets_tx.payload.fragment.data := io.msg_read_rsp.payload.fragment
        }
        io.packets_tx.payload.last := io.msg_read_rsp.payload.last && packetPadFragments === U(0)
        io.packets_tx.valid := io.msg_read_rsp.valid
        io.msg_read_rsp.ready := io.packets_tx.ready
        when (io.msg_read_rsp.lastFire) {
          when (packetPadFragments === U(0)) {
            goto(txComplete)
          } otherwise {
            goto(txPad)
          }
        }
      }
    }
    val txPad = new State {
      whenIsActive {
        io.packets_tx.payload.fragment.length := packetLen
        io.packets_tx.payload.fragment.data := B(0)
        io.packets_tx.payload.last := packetPadFragments === U(1)
        io.packets_tx.valid := True
        when (io.packets_tx.lastFire) {
          goto(txComplete)
        } elsewhen (io.packets_tx.fire) {
          packetPadFragments := packetPadFragments - 1
        }
      }
    }
    val rxComplete = new State {
      whenIsActive {
        io.msg_complete.payload := info.toCompletion(queue, (packetLen + U(12)).resized)
        io.msg_complete.valid := True
        when (io.msg_complete.fire) {
          goto (init)
        }
      }
    }
    val txComplete = new State {
      whenIsActive {
        io.msg_complete.payload := info.toCompletion(queue, U(0))
        io.msg_complete.valid := True
        when (io.msg_complete.fire) {
          goto (init)
        }
      }
    }
  }
}
