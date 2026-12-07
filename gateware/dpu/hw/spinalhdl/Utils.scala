package spinalhdl

import spinal.core._
import spinal.lib._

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
