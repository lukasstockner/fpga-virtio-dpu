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
  val time = UInt(48 bits)
  val user = Bits(104 bits)
  val keep = Bits(4 bits)
  val kind = UInt(3 bits)
}

case class PcieSniffer(cdPcie: ClockDomain) extends Component {
  val io = new Bundle {
    val cq = slave Stream(Fragment(TLP(TLP_CQ_User())))
    val cc = slave Stream(Fragment(TLP(TLP_CC_User())))
    val rq = slave Stream(Fragment(TLP(TLP_RQ_User())))
    val rc = slave Stream(Fragment(TLP(TLP_RC_User())))

    val dmaBus = master(AxiLite4(32, 32))

    val ringStart = in port UInt(32 bits)
    val ringEnd = in port UInt(32 bits)
    val ringRead = in port UInt(32 bits)
    val ringWrite = out port Reg(UInt(32 bits))
    val timer = out port UInt(48 bits)

    val enabled = in port Bool()
  }

  def fromStream[T <: Data](payload: Fragment[TLP[T]], time: UInt): Fragment[SniffedTlp] = {
    val tlp = Fragment(SniffedTlp())
    tlp.fragment.data := payload.fragment.data
    assert(payload.fragment.user.asBits.getWidth <= tlp.fragment.user.getWidth)
    tlp.fragment.time := time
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

  // If both directions share one FIFO, we can end up with a deadlock
  // where the arbiter selects an incoming request, but the core exerts
  // backpressure until it processed the previous one, but that response
  // is in turn blocked by the arbiter (since it selected the other stream).
  val inFifo = StreamFifoCC(Fragment(SniffedTlp()), 512, cdPcie, this.clockDomain)
  val outFifo = StreamFifoCC(Fragment(SniffedTlp()), 512, cdPcie, this.clockDomain)

  val enabled = Reg(Bool) init False
  val push = new ClockingArea(cdPcie) {
    val timer = CounterFreeRun(48 bits)
    val enabledCC = Delay(BufferCC.withTag(enabled), 1)
    inFifo.io.push << StreamArbiterFactory.roundRobin.fragmentLock.onArgs(
      io.cq.map(fromStream(_, timer.value)).discardWhen(!enabledCC),
      io.rc.map(fromStream(_, timer.value)).discardWhen(!enabledCC),
    ).s2mPipe().m2sPipe()
    outFifo.io.push << StreamArbiterFactory.roundRobin.fragmentLock.onArgs(
      io.cc.map(fromStream(_, timer.value)).discardWhen(!enabledCC),
      io.rq.map(fromStream(_, timer.value)).discardWhen(!enabledCC),
    ).s2mPipe().m2sPipe()
  }
  io.timer := fromGray(BufferCC.withTag(toGray(push.timer)))

  val merged = StreamArbiterFactory.roundRobin.fragmentLock.onArgs(inFifo.io.pop, outFifo.io.pop)
  merged.setBlocked()

  when (io.enabled.rise()) {
    io.ringWrite := io.ringStart
    enabled := True
  }
  when (io.enabled.fall()) {
    io.ringWrite := 0
    enabled := False
  }

  val dw = Counter(9)
  val awDone = Reg(Bool()) setWhen(io.dmaBus.aw.fire)
  val wDone = Reg(Bool()) setWhen(io.dmaBus.w.fire)

  io.dmaBus.aw.payload.addr := io.ringWrite
  io.dmaBus.aw.payload.setUnprivileged
  io.dmaBus.aw.valid := False

  io.dmaBus.w.payload.data := (merged.payload.last ## merged.payload.fragment.asBits).subdivideIn(32 bits)(dw.value)
  io.dmaBus.w.payload.setStrb
  io.dmaBus.w.valid := False

  io.dmaBus.b.setBlocked()

  io.dmaBus.ar.setIdle()
  io.dmaBus.r.setBlocked()

  new StateMachine {
    // Write one DW at a time when we have data in the FIFO
    val sendWrite: State = new State with EntryPoint {
      onEntry {
        awDone := False
        wDone := False
      }
      whenIsActive {
        // Technically wastes one entry, but allows distinguishing full vs empty
        val full = io.ringWrite === io.ringRead

        when (merged.valid && enabled && !full) {
          io.dmaBus.aw.valid := !awDone
          io.dmaBus.w.valid := !wDone
          when ((awDone || io.dmaBus.aw.fire) && (wDone || io.dmaBus.w.fire)) {
            // Increment to next DW
            dw.increment()
            // Pop from FIFO if we just wrote the last DW
            merged.ready := dw.willOverflow
            // Increment write pointer
            val nextWrite = io.ringWrite + U(4)
            io.ringWrite := Mux(nextWrite >= io.ringEnd, io.ringStart, nextWrite)
            // Wait for write to be completed
            goto(waitWrite)
          }
        }
      }
    }
    // Wait for confirmation before issuing next write
    val waitWrite = new State {
      whenIsActive {
        io.dmaBus.b.ready := True
        when (io.dmaBus.b.fire) {
          goto (sendWrite)
        }
      }
    }
  }
}
