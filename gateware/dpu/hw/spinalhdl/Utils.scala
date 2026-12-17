package spinalhdl

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.amba4.axilite.AxiLite4Config
import spinal.lib.bus.amba4.axilite.AxiLite4

// Multiplexes a request-response stream pair, so that the response
// goes to the same upstream pair that sent the request.
case class ReqRspMultiplex[Q <: Data, R <: Data](reqType: HardType[Q], rspType: HardType[R], count: Int, depth: Int = 2) extends Component {
  val io = new Bundle {
    // Joined downstream
    val req = master Stream reqType
    val rsp = slave Stream rspType
    // Upstreams
    val reqs = Vec.fill(count)(slave Stream reqType)
    val rsps = Vec.fill(count)(master Stream rspType)
    // Signal that the response is complete
    val rsp_done = in port Bool()
  }

  val arb = StreamArbiterFactory.roundRobin.transactionLock.buildOn(io.reqs)
  val src = StreamFifo(arb.io.chosen, depth)
  arb.io.output.continueWhen(src.io.push.ready) >> io.req
  src.io.push.payload := arb.io.chosen
  src.io.push.valid := arb.io.output.fire

  val demux = StreamDemux(io.rsp.continueWhen(src.io.pop.valid), src.io.pop.payload, count).lazyZip(io.rsps).foreach(_ >> _)
  src.io.pop.ready := io.rsp_done

  def connect(inputs: Seq[(Stream[Q], Stream[R])]): ReqRspMultiplex[Q, R] = {
    for (((req, rsp), i) <- inputs.zipWithIndex) {
      io.reqs(i) << req
      io.rsps(i) >> rsp
    }
    this
  }
}

object ReqRspMultiplex {
  def apply[Q <: Data, R <: Data](req: Stream[Q], rsp: Stream[R], count: Int, pipe: StreamPipe) : ReqRspMultiplex[Q, R] = {
    val mux = new ReqRspMultiplex(req.payload, rsp.payload, count)
    val rspPipe = pipe(rsp)
    pipe(mux.io.req) >> req
    mux.io.rsp << rspPipe
    mux.io.rsp_done := rspPipe.fire
    mux
  }
  def fragmentRsp[Q <: Data, R <: Data](req: Stream[Q], rsp: Stream[Fragment[R]], count: Int, pipe: StreamPipe) : ReqRspMultiplex[Q, Fragment[R]] = {
    val mux = new ReqRspMultiplex(req.payload, rsp.payload, count)
    val rspPipe = pipe(rsp)
    pipe(mux.io.req) >> req
    mux.io.rsp << rspPipe
    mux.io.rsp_done := rspPipe.lastFire
    mux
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

case class AxiLite4CC(c: AxiLite4Config, mCd: ClockDomain, sCd: ClockDomain) extends Component {
  val io = new Bundle {
    val m = slave(AxiLite4(c))
    val s = master(AxiLite4(c))
  }

  val aw = StreamFifoCC(io.m.aw, io.s.aw, 4, mCd, sCd)
  val w = StreamFifoCC(io.m.w, io.s.w, 4, mCd, sCd)
  val b = StreamFifoCC(io.s.b, io.m.b, 4, sCd, mCd)
  val ar = StreamFifoCC(io.m.ar, io.s.ar, 4, mCd, sCd)
  val r = StreamFifoCC(io.s.r, io.m.r, 4, sCd, mCd)
}

// Note: The current design requires the AW transaction to happen before W,
// so the masters must not wait for W to go through before starting AW.
case class AxiLite4Mux(c: AxiLite4Config, num: Int, depth: Int) extends Component {
  val io = new Bundle {
    val m = Vec.fill(num)(slave(AxiLite4(c)))
    val s = master(AxiLite4(c))
  }

  // AR channel: Arbitrate round-robin, push transaction source into AW FIFO, block until AW FIFO has space
  val arArb = StreamArbiterFactory.roundRobin.transactionLock.buildOn(io.m.map(_.ar))
  val arSrc = StreamFifo(arArb.io.chosen, depth)
  arArb.io.output.continueWhen(arSrc.io.push.ready) >> io.s.ar
  arSrc.io.push.payload := arArb.io.chosen
  arSrc.io.push.valid := arArb.io.output.fire

  // R channel: Take from the source of the previous AR transaction, block until AW FIFO has data
  StreamDemux(io.s.r.continueWhen(arSrc.io.pop.valid), arSrc.io.pop.payload, num).lazyZip(io.m).foreach(_ >> _.r)
  arSrc.io.pop.ready := io.s.r.fire

  // AW channel: Arbitrate round-robin, push transaction source into FIFO, block until FIFO has space
  val awArb = StreamArbiterFactory.roundRobin.transactionLock.buildOn(io.m.map(_.aw))
  val awSrc = StreamFifo(awArb.io.chosen, depth)
  awArb.io.output.continueWhen(awSrc.io.push.ready) >> io.s.aw
  awSrc.io.push.payload := awArb.io.chosen
  awSrc.io.push.valid := awArb.io.output.fire

  // W channel: Take from the source of the previous AW transaction, push that source into W FIFO, block until AW FIFO has data and W FIFO has space
  val wSrc = StreamFifo(awArb.io.chosen, depth)
  StreamMux(awSrc.io.pop.payload, io.m.map(_.w)).continueWhen(awSrc.io.pop.valid && wSrc.io.push.ready) >> io.s.w
  awSrc.io.pop.ready := io.s.w.fire
  wSrc.io.push.payload := awSrc.io.pop.payload
  wSrc.io.push.valid := io.s.w.fire

  // B channel: Take from the source of the previous W transaction, block until W FIFO has data
  StreamDemux(io.s.b.continueWhen(wSrc.io.pop.valid), wSrc.io.pop.payload, num).lazyZip(io.m).foreach(_ >> _.b)
  wSrc.io.pop.ready := io.s.b.fire
}
