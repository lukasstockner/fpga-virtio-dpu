package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axilite._
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class SniffedTlp() extends Bundle {
  val data = Bits(128 bits)
  val user = Bits(120 bits)
  val keep = Bits(4 bits)
  val kind = UInt(3 bits)
}

case class PcieSniffer(cdPcie: ClockDomain) extends Component {
  val io = new Bundle {
    val cq = slave Stream(Fragment(TLP(TLP_CQ_User())))
    val cc = slave Stream(Fragment(TLP(TLP_CC_User())))
    val rq = slave Stream(Fragment(TLP(TLP_RQ_User())))
    val rc = slave Stream(Fragment(TLP(TLP_RC_User())))

    val dmaBus = master(AxiLite4WriteOnly(AxiLite4Config(32, 32)))

    val writeAddressSet = slave Flow(UInt(32 bits))
    val writeAddress = out port Reg(UInt(32 bits))
    val writeAddressEnd = in port UInt(32 bits)

    val enabled = in port Bool()
  }

  def fromStream[T <: Data](payload: Fragment[TLP[T]]): Fragment[SniffedTlp] = {
    val tlp = Fragment(SniffedTlp())
    tlp.fragment.data := payload.fragment.data
    tlp.fragment.user := payload.fragment.user.asBits.resized
    tlp.fragment.keep := payload.fragment.keep_dw
    tlp.fragment.kind := (payload.fragment.user match {
      case _: TLP_CQ_User => U(0);
      case _: TLP_CC_User => U(1);
      case _: TLP_RQ_User => U(2);
      case _: TLP_RC_User => U(3);
    })
    tlp.last := payload.last
    tlp
  }

  val cqFifo = StreamFifoCC(Fragment(SniffedTlp()), 128, cdPcie, this.clockDomain)
  val ccFifo = StreamFifoCC(Fragment(SniffedTlp()), 128, cdPcie, this.clockDomain)
  val rqFifo = StreamFifoCC(Fragment(SniffedTlp()), 128, cdPcie, this.clockDomain)
  val rcFifo = StreamFifoCC(Fragment(SniffedTlp()), 128, cdPcie, this.clockDomain)

  val enabled = RegNext(io.enabled)
  val push = new ClockingArea(cdPcie) {
    val enabledCC = BufferCC.withTag(enabled)
    cqFifo.io.push << io.cq.map(fromStream).discardWhen(!enabledCC)
    ccFifo.io.push << io.cc.map(fromStream).discardWhen(!enabledCC)
    rqFifo.io.push << io.rq.map(fromStream).discardWhen(!enabledCC)
    rcFifo.io.push << io.rc.map(fromStream).discardWhen(!enabledCC)
  }

  val merged = StreamArbiterFactory.roundRobin.fragmentLock.onArgs(cqFifo.io.pop, ccFifo.io.pop, rqFifo.io.pop, rcFifo.io.pop)

  val writeAddressValid = Reg(Bool) init False
  when (io.writeAddressSet.valid) {
    // Align to 8 DW
    io.writeAddress := io.writeAddressSet.payload & U"32'xffffffe0"
    writeAddressValid := True
  }

  val dw = Reg(UInt(3 bits)) init U(0)
  val awDone = Reg(Bool()) setWhen(io.dmaBus.aw.fire)
  val wDone = Reg(Bool()) setWhen(io.dmaBus.w.fire)

  io.dmaBus.aw.payload.addr := io.writeAddress
  io.dmaBus.aw.payload.setUnprivileged
  io.dmaBus.aw.valid := False

  io.dmaBus.w.payload.data := (merged.payload.last ## merged.payload.fragment.asBits).subdivideIn(32 bits)(dw)
  io.dmaBus.w.payload.setStrb
  io.dmaBus.w.valid := False

  merged.ready := False

  new StateMachine {
    // Write one DW at a time when we have data on the merged stream
    val sendWrite: State = new State with EntryPoint {
      onEntry {
        awDone := False
        wDone := False
      }
      whenIsActive {
        when (merged.valid && writeAddressValid) {
          io.dmaBus.aw.valid := !awDone
          io.dmaBus.w.valid := !wDone
          when ((awDone || io.dmaBus.aw.fire) && (wDone || io.dmaBus.w.fire)) {
            // Pop from merged stream if we just wrote the last DW
            merged.ready := (dw === U(7))
            // Increment to next DW
            dw := dw + 1
            // Increment address (if we're at the end, just overwrite in place)
            val nextAddress = io.writeAddress + U(4)
            when (nextAddress < io.writeAddressEnd) {
              io.writeAddress := nextAddress
            }
            goto(waitWrite)
          }
        }
      }
    }
    // Wait for confirmation before issuing next write
    val waitWrite = new State {
      whenIsActive {
        when (io.dmaBus.b.fire) {
          goto (sendWrite)
        }
      }
    }
    io.dmaBus.b.ready := isActive(waitWrite)
  }
}
