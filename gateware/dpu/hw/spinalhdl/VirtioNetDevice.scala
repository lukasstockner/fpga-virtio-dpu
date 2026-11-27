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
  io.packets_tx.setIdle()
  io.packets_rx.foreach(_.setBlocked())

  // Multiplex message-complete requests from RX and TX sections.
  val rxComplete = Stream (MessageCompleteReq(pcieS))
  val txComplete = Stream (MessageCompleteReq(pcieS))
  StreamArbiterFactory.roundRobin.transactionLock.onArgs(rxComplete, txComplete) >> io.msg_complete
  rxComplete.setIdle()
  txComplete.setIdle()

  // Multiplex message-info requests from RX and TX sections.
  val msg_info_multiplexer = QueueQueryMultiplex(UInt(pcieS.queueBits), MessageInfo(pcieS), 2)
  msg_info_multiplexer.io.req.toFlow >-> io.msg_info_req
  msg_info_multiplexer.io.rsp << io.msg_info_rsp.toFlow
  val rxReq = Stream(UInt(pcieS.queueBits))
  val txReq = Stream(UInt(pcieS.queueBits))
  val rxRsp = Flow(MessageInfo(pcieS))
  val txRsp = Flow(MessageInfo(pcieS))
  msg_info_multiplexer.connect(List((rxReq, rxRsp), (txReq, txRsp)))
  rxReq.setIdle()
  txReq.setIdle()

  val rx = new StateMachine {
    val arbiter = StreamArbiterFactory.roundRobin.noLock.build(Bool, 3)
    arbiter.io.inputs.foreach(_.payload.assignDontCare())
    for (i <- 0 to 2) {
      arbiter.io.inputs(i).valid := io.msg_queues_ready(2*i) && io.packets_rx(i).valid
    }
    arbiter.io.output.setBlocked()

    val info = Reg(MessageInfo(pcieS))
    val packetLen = Reg(UInt(14 bits))
    val pickedQueue = Reg(Bool)
    val sentReq = Reg(Bool)
    val func = Reg(UInt(pcieS.funcBits))
    val queue = Reg(UInt(pcieS.queueBits))
    val packets_rx = io.packets_rx(func.resized)
    val init: State = new State with EntryPoint {
      onEntry {
        pickedQueue := False
        sentReq := False
      }
      whenIsActive {
        sentReq.setWhen(rxReq.fire)
        when (!pickedQueue && arbiter.io.output.valid) {
          pickedQueue := True
          arbiter.io.output.ready := True
          func := arbiter.io.chosen.resized
          queue := (arbiter.io.chosen ## U"1'b0").asUInt.resized
          rxReq.payload := (arbiter.io.chosen ## U"1'b0").asUInt.resized
          rxReq.valid := True
        } elsewhen (pickedQueue && !sentReq) {
          // Keep asserting payload/valid until it goes through
          rxReq.payload := queue
          rxReq.valid := True
        }
        when(sentReq && rxRsp.fire) {
          info := rxRsp.payload
          goto(header)
        }
      }
    }
    val header = new State {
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
          goto(dataL)
        }
      }
    }
    val dataL: State = new State {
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
            goto(complete)
          }
        } otherwise {
          io.msg_write.payload.last := False
          packets_rx.ready := False
          when (io.msg_write.fire) {
            goto(dataH)
          }
        }
      }
    }
    val dataH = new State {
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
            goto(complete)
          } otherwise {
            goto(dataL)
          }
        }
      }
    }
    val complete = new State {
      whenIsActive {
        rxComplete.payload := info.toCompletion(queue, (packetLen + U(12)).resized)
        rxComplete.valid := True
        when (rxComplete.fire) {
          goto (init)
        }
      }
    }
  }

  val tx = new StateMachine {
    val arbiter = StreamArbiterFactory.roundRobin.noLock.build(Bool, 3)
    arbiter.io.inputs.foreach(_.payload.assignDontCare())
    for (i <- 0 to 2) {
      arbiter.io.inputs(i).valid := io.msg_queues_ready(2*i+1) && io.packets_tx.ready
    }
    arbiter.io.output.setBlocked()

    val info = Reg(MessageInfo(pcieS))
    val packetLen = Reg(UInt(14 bits))
    // Min packet size is 60B (without FCS), so including the 12B header, we need at least five 32B fragments.
    // For the packet to be valid, it must at least have a virtio-net and an L2 header (12B and 14B), so we must
    // have at least two real fragments, so the most padding fragments we might need are three.
    val packetPadFragments = Reg(UInt(2 bits))
    val pickedQueue = Reg(Bool)
    val sentReq = Reg(Bool)
    val func = Reg(UInt(pcieS.funcBits))
    val queue = Reg(UInt(pcieS.queueBits))
    val init: State = new State with EntryPoint {
      onEntry {
        pickedQueue := False
        sentReq := False
      }
      whenIsActive {
        sentReq.setWhen(txReq.fire)
        when (!pickedQueue && arbiter.io.output.valid) {
          pickedQueue := True
          arbiter.io.output.ready := True
          func := arbiter.io.chosen.resized
          queue := (arbiter.io.chosen ## U"1'b1").asUInt.resized
          txReq.payload := (arbiter.io.chosen ## U"1'b1").asUInt.resized
          txReq.valid := True
        } elsewhen (pickedQueue && !sentReq) {
          // Keep asserting payload/valid until it goes through
          txReq.payload := queue
          txReq.valid := True
        }
        when(sentReq && txRsp.fire) {
          info := txRsp.payload
          goto(read)
        }
      }
    }
    val read = new State {
      whenIsActive {
        io.msg_read_req.payload.slot := info.readSlot
        io.msg_read_req.payload.pos := U(0)
        // Round up to 16B (fragment length), divide by 16, then subtract 1 because end is inclusive
        io.msg_read_req.payload.end := (info.readLen - U(1))(pcieS.readBufferBits.value-1 downto 4)
        io.msg_read_req.valid := True
        when (io.msg_read_req.fire) {
          goto(forward)
        }
        // Packet must be at least 64B (incl. FCS), so pad if needed
        packetLen := (info.readLen - U(12)).max(U(60)).resized
        when (info.readLen > U(12 + 14 + 9216)) {
          // Too long (max is 12B virtio header + 14 Eth header + 9216 MTU), drop
          io.msg_read_req.valid := False
          goto(complete)
        } elsewhen (info.readLen < U(26)) {
          // Too short, drop
          io.msg_read_req.valid := False
          goto(complete)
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
    val forward = new State {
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
            goto(complete)
          } otherwise {
            goto(pad)
          }
        }
      }
    }
    val pad = new State {
      whenIsActive {
        io.packets_tx.payload.fragment.length := packetLen
        io.packets_tx.payload.fragment.data := B(0)
        io.packets_tx.payload.last := packetPadFragments === U(1)
        io.packets_tx.valid := True
        when (io.packets_tx.lastFire) {
          goto(complete)
        } elsewhen (io.packets_tx.fire) {
          packetPadFragments := packetPadFragments - 1
        }
      }
    }
    val complete = new State {
      whenIsActive {
        txComplete.payload := info.toCompletion(queue, U(0))
        txComplete.valid := True
        when (txComplete.fire) {
          goto (init)
        }
      }
    }
  }
}
