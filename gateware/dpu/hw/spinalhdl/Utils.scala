package spinalhdl

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._

// Multiplexes a request-response stream pair, so that the response
// goes to the same upstream pair that sent the request.
case class ReqRspMultiplex[Q <: Data, R <: Data](reqType: HardType[Q], rspType: HardType[R], count: Int) extends Component {
  val io = new Bundle {
    // Joined downstream
    val req = master Stream reqType
    val rsp = slave Stream rspType
    // Upstreams
    val reqs = Vec.fill(count)(slave Stream reqType)
    val rsps = Vec.fill(count)(master Stream rspType)
  }
  io.req.setIdle()

  // Whether a request is in-flight.
  val inFlight = Reg(Bool) init False clearWhen(io.rsp.fire) setWhen(io.req.fire)
  // The source of the current in-flight request.
  val source = Reg(UInt(BigInt(count - 1).bitLength bits))
  // Shortcut - we can already send the next request if we're forwarding
  // the response to the last one in this cycle.
  val busy = inFlight && !io.rsp.fire

  // Forward requests if not busy.
  var ready = io.req.ready && !busy
  for ((req, i) <- io.reqs.zipWithIndex) {
    req.ready := ready
    when (req.fire) {
      source := U(i)
      io.req.payload := req.payload
      io.req.valid := True
    }
    // Give priority to upstreams at the start of the list.
    ready = ready && !req.fire
  }

  for ((rsp, i) <- io.rsps.zipWithIndex) {
    rsp.valid := io.rsp.valid && source === U(i)
    rsp.payload := io.rsp.payload
  }
  io.rsp.ready := inFlight && io.rsps(source).ready

  def connect(inputs: Seq[(Stream[Q], Stream[R])]) = {
    for (((req, rsp), i) <- inputs.zipWithIndex) {
      io.reqs(i) << req
      io.rsps(i) >> rsp
    }
  }
}

case class WishboneReq(c: WishboneConfig) extends Bundle {
  val ADR = UInt(c.addressWidth bits)
  val MOSI = Bits(c.dataWidth bits)
  val SEL = c.useSEL generate Bits(c.selWidth bits)
  val WE = Bool()
}

case class WishboneCC(c: WishboneConfig, mCd: ClockDomain, sCd: ClockDomain) extends Component {
  val io = new Bundle {
    val m = slave(Wishbone(c))
    val s = master(Wishbone(c))
  }

  val req = new StreamCCByToggle(WishboneReq(c), mCd, sCd)
  val rsp = new StreamCCByToggle(Bits(c.dataWidth bits), sCd, mCd)
  val m = new ClockingArea(mCd) {
    val active = io.m.CYC && io.m.STB

    val inflight = Reg(Bool) init False setWhen(req.io.input.fire) clearWhen(rsp.io.output.fire) clearWhen(!active)

    req.io.input.valid := active && !inflight
    req.io.input.payload.ADR := io.m.ADR
    req.io.input.payload.MOSI := io.m.DAT_MOSI
    if (c.useSEL) req.io.input.payload.SEL := io.m.SEL
    req.io.input.payload.WE := io.m.WE

    // Always pop response to keep unblocked, even if the master cancelled the request
    rsp.io.output.ready := True
    io.m.ACK := rsp.io.output.valid && active
    io.m.DAT_MISO := rsp.io.output.payload
  }
  val s = new ClockingArea(sCd) {
    io.s.CYC := req.io.output.valid
    io.s.STB := req.io.output.valid
    io.s.ADR := req.io.output.payload.ADR
    io.s.DAT_MOSI := req.io.output.payload.MOSI
    if (c.useSEL) io.s.SEL := req.io.output.payload.SEL
    io.s.WE := req.io.output.payload.WE

    // Pop on completion
    req.io.output.ready := io.s.ACK

    rsp.io.input.valid := io.s.ACK
    rsp.io.input.payload := io.s.DAT_MISO
  }
}

object WishboneUtils {
  implicit class WishboneExt(val w: Wishbone) extends AnyVal {
    def adapt(c: WishboneConfig, adaptAddr: Boolean, adaptData: Boolean): Wishbone = {
      val adapted = new Wishbone(c)
      WishboneAdapter(w, adapted, adaptAddr, adaptData)
      adapted
    }
    def cc(mCd: ClockDomain, sCd: ClockDomain): Wishbone = {
      val cc = new WishboneCC(w.config, mCd, sCd)
      cc.io.m << w
      cc.io.s
    }
  }
}
