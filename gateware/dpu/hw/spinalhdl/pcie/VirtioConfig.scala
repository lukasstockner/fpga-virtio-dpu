package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping
import spinal.lib.fsm.StateMachine
import spinal.lib.fsm.State
import spinal.lib.fsm.EntryPoint

case class VirtioQueueInfo() extends Bundle {
  val size = UInt(16 bits)
  val msix_vector = UInt(16 bits)
  val desc = UInt(64 bits)
  val driver = UInt(64 bits)
  val device = UInt(64 bits)
}

case class QueueQueryMultiplex[Q <: Data, R <: Data](reqType: HardType[Q], rspType: HardType[R], count: Int) extends Component {
  val io = new Bundle {
    val req = master Stream reqType
    val rsp = slave Flow rspType
    val reqs = Vec.fill(count)(slave Stream reqType)
    val rsps = Vec.fill(count)(master Flow rspType)
  }
  io.req.setIdle()

  val inFlight = Reg(Bool) init False
  val source = Reg(UInt(BigInt(count - 1).bitLength bits))
  val blocked = inFlight && !io.rsp.valid
  for ((rsp, i) <- io.rsps.zipWithIndex) {
    rsp.valid := io.rsp.valid && source === U(i)
    rsp.payload := io.rsp.payload
  }
  inFlight.clearWhen(io.rsp.fire)

  var ready = io.req.ready && !blocked
  for ((req, i) <- io.reqs.zipWithIndex) {
    req.ready := ready
    when (req.fire) {
      source := U(i)
      io.req.payload := req.payload
      io.req.valid := True
    }
    ready = ready && !req.fire
  }
  inFlight.setWhen(io.req.fire)

  def connect(inputs: Seq[(Stream[Q], Flow[R])]) = {
    for (((req, rsp), i) <- inputs.zipWithIndex) {
      io.reqs(i) << req
      io.rsps(i) >> rsp
    }
  }
}

case class VirtioConfigCommon(queueBits: BitCount, numQueues: Int, numFunctions: Int) extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(16, 32, selWidth = 4)))

    val queue_info_req = slave Stream (UInt(queueBits))
    val queue_info_rsp = master Flow (VirtioQueueInfo())
    val queue_enable = out Bits(numQueues bits)
  }

  val isActive = io.bus.CYC & io.bus.STB
  val isWrite = io.bus.WE & io.bus.SEL.orR

  val func = io.bus.ADR(15 downto 8).resize(BigInt(numFunctions-1).bitCount bits)

  val device_feature_select = Vec.fill(numFunctions)(Reg(UInt(32 bits)) init U(0))
  // VIRTIO_NET_F_MTU(3)
  // VIRTIO_NET_F_MAC (5)
  // VIRTIO_NET_F_STATUS (16)
  // VIRTIO_F_VERSION_1(32)
  // VIRTIO_F_ACCESS_PLATFORM(33)
  // VIRTIO_F_RING_PACKED(34)
  // VIRTIO_F_IN_ORDER(35)
  // VIRTIO_F_ORDER_PLATFORM(36)
  // VIRTIO_F_SR_IOV(37)
  // VIRTIO_F_NOTIFICATION_DATA(38)
  // VIRTIO_NET_F_SPEED_DUPLEX(63)
  val device_features = Vec(B"32'b10000000000101000", B"32'b10000000000000000000000001111111")
  // TODO: Relax?
  // VIRTIO_F_VERSION_1(32)
  // VIRTIO_F_RING_PACKED(34)
  val mandatory_features = Vec(B"32'b0", B"32'b101")
  val driver_feature_select = Vec.fill(numFunctions)(Reg(UInt(32 bits)) init U(0))
  val driver_features = Vec.fill(numFunctions)(Vec.fill(2)(Reg(Bits(32 bits)) init B(0)))
  val features_valid = driver_features.map(f => (f & mandatory_features) === mandatory_features)

  val config_msix_vector = Vec.fill(numFunctions)(Reg(UInt(16 bits)) init U"16'xFFFF")
  val num_queues = U(2).resize(16 bits) // TODO

  val device_status = Vec.fill(numFunctions)(Reg(Bits(8 bits)) init B(0))
  val config_generation = U"8'd0"
  val queue_select_reg = Vec.fill(numFunctions)(Reg(UInt(16 bits)) init U(0))

  val queue_select = queue_select_reg.map(_.resize(1 bits)) // TODO
  val queue_select_valid = queue_select_reg.map(_ < 2) // TODO

  // Note on the timing here:
  // The reads are synchronous, so it takes a clock cycle for newly written data to appear, or for the
  // correct data to appear after changing the selected queue.
  // This is not a concern for the Wishbone bus, since it will never read and write in the same cycle.
  // For the `QueueQueryChannel`s, it means we need to delay assertion of `ready` by one cycle to match
  // the data pipeline delay.

  val queue_size = Mem(UInt(16 bits), numQueues).init((0 until numQueues).map(_ => U"16'x40"))
  val queue_msix_vector = Mem(UInt(16 bits), numQueues).init((0 until numQueues).map(_ => U"16'xFFFF"))
  val queue_enable = Reg(Bits(numQueues bits)) init B(0)
  val queue_notify_off = B"16'x0000"

  val queue_desc_lo = Mem(UInt(32 bits), numQueues)
  val queue_desc_hi = Mem(UInt(32 bits), numQueues)
  val queue_driver_lo = Mem(UInt(32 bits), numQueues)
  val queue_driver_hi = Mem(UInt(32 bits), numQueues)
  val queue_device_lo = Mem(UInt(32 bits), numQueues)
  val queue_device_hi = Mem(UInt(32 bits), numQueues)

  val queue_notif_config_data = B"16'x0000"
  val queue_reset = B"16'x0000"
  val admin_queue_index = B"16'x0000"
  val admin_queue_num = B"16'x0000"

  // Provide queue info to other modules
  io.queue_enable := queue_enable
  io.queue_info_req.ready := True
  io.queue_info_rsp.valid := RegNext(io.queue_info_req.valid)
  val req_queue = io.queue_info_req.payload
  io.queue_info_rsp.payload.size := queue_size.readSync(req_queue)
  io.queue_info_rsp.payload.msix_vector := queue_msix_vector.readSync(req_queue)
  io.queue_info_rsp.payload.desc := (queue_desc_hi.readSync(req_queue) ## queue_desc_lo.readSync(req_queue)).asUInt
  io.queue_info_rsp.payload.driver := (queue_driver_hi.readSync(req_queue) ## queue_driver_lo.readSync(req_queue)).asUInt
  io.queue_info_rsp.payload.device := (queue_device_hi.readSync(req_queue) ## queue_device_lo.readSync(req_queue)).asUInt

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := False
  when (isActive && io.bus.ADR(15 downto 8) < U(numFunctions)) {
    io.bus.ACK := True

    // General fields
    switch (io.bus.ADR(7 downto 0)) {
      is(U(0)) {
        io.bus.DAT_MISO := device_feature_select(func).asBits
        when (isWrite) { device_feature_select(func).assignFromBits(io.bus.DAT_MOSI) }
      }
      is(U(1)) {
        switch(device_feature_select(func)) {
          is(U(0)) { io.bus.DAT_MISO := device_features(0) }
          is(U(1)) { io.bus.DAT_MISO := device_features(1) }
        }
      }
      is(U(2)) {
        io.bus.DAT_MISO := driver_feature_select(func).asBits
        when (isWrite) { driver_feature_select(func).assignFromBits(io.bus.DAT_MOSI) }
      }
      is(U(3)) {
        switch(driver_feature_select(func)) {
          is(U(0)) { io.bus.DAT_MISO := driver_features(func)(0) }
          is(U(1)) { io.bus.DAT_MISO := driver_features(func)(1) }
        }
        when (isWrite) {
          switch(driver_feature_select(func)) {
            is(U(0)) { driver_features(func)(0) := io.bus.DAT_MOSI }
            is(U(1)) { driver_features(func)(1) := io.bus.DAT_MOSI }
          }
        }
      }
      is(U(4)) {
        io.bus.DAT_MISO := num_queues.asBits ## config_msix_vector(func).asBits
        when (isWrite && io.bus.SEL(0)) { config_msix_vector(func).assignFromBits(io.bus.DAT_MOSI(15 downto 0)) }
      }
      is(U(5)) {
        io.bus.DAT_MISO := queue_select_reg(func).asBits ## config_generation.asBits ## device_status(func).asBits
        when (isWrite && io.bus.SEL(0)) {
          device_status(func).assignFromBits(io.bus.DAT_MOSI(7 downto 0))
          when (!features_valid(func)) { device_status(func)(3) := False }
        }
        when (isWrite && io.bus.SEL(2)) {
          queue_select_reg(func).assignFromBits(io.bus.DAT_MOSI(31 downto 16))
        }
      }
      is(U(14)) {
        io.bus.DAT_MISO := queue_reset ## queue_notif_config_data
      }
      is(U(15)) {
        io.bus.DAT_MISO := admin_queue_num ## admin_queue_index
      }
    }

    // Per-queue fields
    when (queue_select_valid(func)) {
      val queue_num = queue_select(func) + (func << 1) // TODO
      switch (io.bus.ADR(7 downto 0)) {
        is(U(6)) {
          val queue_size_read = queue_size.readWriteSync(queue_num, io.bus.DAT_MOSI(15 downto 0).asUInt, True, ConditionalContext.isTrue() & isWrite & io.bus.SEL(0), duringWrite = doRead)
          val queue_msix_vector_read = queue_msix_vector.readWriteSync(queue_num, io.bus.DAT_MOSI(31 downto 16).asUInt, True, ConditionalContext.isTrue() & isWrite & io.bus.SEL(2), duringWrite = doRead)
          io.bus.DAT_MISO := queue_msix_vector_read ## queue_size_read
        }
        is(U(7)) {
          io.bus.DAT_MISO := queue_notify_off ## Mux(queue_enable(queue_num), U"16'x1", U"16'x0")
          when (isWrite & io.bus.SEL(0)) {
            queue_enable(queue_num) := io.bus.DAT_MOSI(0)
          }
        }
        is(U(8)) {
          io.bus.DAT_MISO := queue_desc_lo.readWriteSync(queue_num, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(9)) {
          io.bus.DAT_MISO := queue_desc_hi.readWriteSync(queue_num, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(10)) {
          io.bus.DAT_MISO := queue_driver_lo.readWriteSync(queue_num, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(11)) {
          io.bus.DAT_MISO := queue_driver_hi.readWriteSync(queue_num, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(12)) {
          io.bus.DAT_MISO := queue_device_lo.readWriteSync(queue_num, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(13)) {
          io.bus.DAT_MISO := queue_device_hi.readWriteSync(queue_num, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
      }
    }
  } elsewhen (isActive) {
    io.bus.ACK := True
  }
}

case class VirtioConfigNotify(queueBits: BitCount) extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(16, 32, selWidth = 4)))

    val queue_kick = master Flow(UInt(queueBits))
  }

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := io.bus.CYC & io.bus.STB

  // Might be 2- or 4-byte, depending on whether VIRTIO_F_NOTIFICATION_DATA was negotiated.
  // Can just check io.bus.SEL here to find out, but we don't use the extended data anyways at the moment.

  io.queue_kick.valid := io.bus.ACK
  io.queue_kick.payload := io.bus.DAT_MOSI(queueBits.value-1 downto 0).asUInt
}

case class VirtioConfigISR() extends Component {
  val io = new Bundle {
    // 1B -> 1 DW -> no address needed
    val bus = slave(new Wishbone(WishboneConfig(16, 32, selWidth = 4)))
  }

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := io.bus.CYC & io.bus.STB
}

case class VirtioConfigDeviceNet() extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(16, 32, selWidth = 4)))
  }

  val mac = B"48'xb7b6b5b4b3b2"
  val status = B"16'b01"  // VIRTIO_NET_S_LINK_UP
  val max_virtqueue_pairs = U"16'd1"
  val mtu = U"16'd9216"
  val speed = U"32'd40000"  // 40GbE
  val duplex = B"8'x01"  // Full duplex
  val rss_max_key_size = U"8'd0"
  val rss_max_indirection_table_length = U"16'd0"
  val supported_hash_types = B"32'd0"
  val supported_tunnel_types = B"32'd0"

  val isActive = io.bus.CYC & io.bus.STB
  io.bus.DAT_MISO := B(0)
  io.bus.ACK := False
  when (isActive) {
    io.bus.ACK := True

    switch (io.bus.ADR(7 downto 0)) {
      is(U(0)) {
        io.bus.DAT_MISO := mac(31 downto 0)
      }
      is(U(1)) {
        io.bus.DAT_MISO := status ## mac(47 downto 32)
      }
      is(U(2)) {
        io.bus.DAT_MISO := mtu ## max_virtqueue_pairs
      }
      is(U(3)) {
        io.bus.DAT_MISO := speed.asBits
      }
      is(U(4)) {
        io.bus.DAT_MISO := rss_max_indirection_table_length ## rss_max_key_size ## duplex
      }
      is(U(5)) {
        io.bus.DAT_MISO := supported_hash_types
      }
      is(U(6)) {
        io.bus.DAT_MISO := supported_tunnel_types
      }
    }
  }
}

case class MsiXVector() extends Bundle {
  val addr = UInt(64 bits)
  val data = UInt(32 bits)
}

case class VirtioMsiX() extends Component {
  val io = new Bundle {
    val bus_vec = slave(new Wishbone(WishboneConfig(16, 32, selWidth = 4)))
    val bus_pba = slave(new Wishbone(WishboneConfig(16, 32, selWidth = 4)))

    val trigger = slave Flow(UInt(2 bits))

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
  }

  io.req.setIdle()

  val addr = Vec.fill(4)(Reg(UInt(64 bits)) init U(0))
  val data = Vec.fill(4)(Reg(Bits(32 bits)) init B(0))
  val mask = Vec.fill(4)(Reg(Bool()) init True)
  val pba = Vec.fill(4)(Reg(Bool()) init False)

  val isActive = io.bus_vec.CYC & io.bus_vec.STB
  val isWrite = io.bus_vec.WE & io.bus_vec.SEL.orR
  val field = io.bus_vec.ADR(1 downto 0)
  val vector = io.bus_vec.ADR(3 downto 2)
  io.bus_vec.DAT_MISO := B(0)
  io.bus_vec.ACK := False
  when (isActive) {
    io.bus_vec.ACK := True
    switch (field) {
      is(U(0)) {
        io.bus_vec.DAT_MISO := addr(vector)(31 downto 0).asBits
        when (isWrite) { addr(vector)(31 downto 0) := io.bus_vec.DAT_MOSI.asUInt }
      }
      is(U(1)) {
        io.bus_vec.DAT_MISO := addr(vector)(63 downto 32).asBits
        when (isWrite) { addr(vector)(63 downto 32) := io.bus_vec.DAT_MOSI.asUInt }
      }
      is(U(2)) {
        io.bus_vec.DAT_MISO := data(vector)
        when (isWrite) { data(vector) := io.bus_vec.DAT_MOSI }
      }
      is(U(3)) {
        io.bus_vec.DAT_MISO := B"31'b0" ## mask(vector)
        when (isWrite) { mask(vector) := io.bus_vec.DAT_MOSI(0) }
      }
    }
  }

  io.bus_pba.DAT_MISO := pba.asBits.resized
  io.bus_pba.ACK := False

  when (io.bus_pba.CYC & io.bus_pba.STB) {
    when (io.bus_pba.SEL(0)) {
      pba.assignFromBits(io.bus_pba.DAT_MOSI.resized)
    }
    io.bus_pba.ACK := True
  }

  // Make sure we handle triggers even while sending another interrupt.
  val fireCtr = Vec.fill(4)(Reg(UInt(6 bits)) init U(0))
  val fireTimer = Vec.fill(4)(Reg(UInt(10 bits)) init U(0))
  when (io.trigger.fire) {
    pba(io.trigger.payload) := True
    when (!fireCtr(io.trigger.payload).andR) {
      fireCtr(io.trigger.payload) := fireCtr(io.trigger.payload) + 1
    }
  }
  fireTimer.zip(pba).foreach{case (timer, pending) => when (pending && !timer.andR) {timer := timer + 1}}

  // Interrupts may be deferred while the vector is masked, and must be send once the vector is unmasked.
  // Therefore, whenever we have pending & ~mask, we want to send an interrupt.
  // This is also a convenient way to handle incoming interrupt triggers while we're busy sending another -
  // just set PBA, so we'll do it later.
  val pending = pba.asBits & ~mask.asBits & (fireCtr.map(_.andR).asBits | fireTimer.map(_.andR).asBits)

  val fsm = new StateMachine {
    val vector = Reg(UInt(2 bits))

    // Entry point state: Wait for an interrupt to be pending.
    val idle = new State with EntryPoint {
      whenIsActive {
        when (pending.orR) {
          val selected = OHToUInt(OHMasking.first(pending))
          vector := selected
          pba(selected) := False
          fireCtr(selected).setAllTo(False)
          fireTimer(selected).setAllTo(False)
          goto(sendHeader)
        }
      }
    }
    // Send the first fragment of the MSI-X write (contains the header).
    val sendHeader = new State {
      whenIsActive {
        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := addr(vector)(63 downto 2)
        desc.dwordCount := U(1)
        desc.reqType := B"4'b0001"
        desc.poisoned := False
        desc.requesterFunc := U(0)
        desc.requesterBus := U(0)
        desc.requesterIdEnable := False
        desc.tag := U(4)
        desc.completerFunc := U(0)
        desc.completerBus := U(0)
        desc.tc := B(0)
        desc.attrs.noSnoop := False
        desc.attrs.idBasedOrdering := False
        // Interrupts must obey ordering, otherwise they might overtake data writes before them.
        desc.attrs.relaxedOrdering := False
        desc.forceECRC := False

        io.req.valid := True
        io.req.payload.last := False
        io.req.payload.fragment.data := desc.asBits
        io.req.payload.fragment.keep_dw := B"4'b1111"
        io.req.payload.fragment.user.first_be := B"4'b1111"
        io.req.payload.fragment.user.last_be := B"4'b0000"

        when(io.req.fire) {
          goto(sendData)
        }
      }
    }
    // Send the second fragment of the MSI-X write (contains the data).
    val sendData: State = new State {
      whenIsActive {
        io.req.valid := True
        io.req.payload.last := True
        io.req.payload.fragment.data := B"96'b0" ## data(vector)
        io.req.payload.fragment.keep_dw := B"4'b0001"
        io.req.payload.fragment.user.first_be := B"4'b1111"
        io.req.payload.fragment.user.last_be := B"4'b0000"

        when(io.req.fire) {
          goto(idle)
        }
      }
    }
  }
}

case class VirtioConfig(queueBits: BitCount, numQueues: Int, numFunctions: Int) extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(20, 32, selWidth = 4)))

    val queue_info_req = slave Stream (UInt(queueBits))
    val queue_info_rsp = master Flow (VirtioQueueInfo())

    val queue_enable = out Bits(numQueues bits)

    val queue_kick = master Flow(UInt(queueBits))

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))

    val msix_trigger = slave Flow(UInt(2 bits))
  }

  def adapt(bus: Wishbone): Wishbone = {
    // TODO: Pass through function (as-is, we could also just use connectTo())
    val master = new Wishbone(io.bus.config)
    bus.SEL := master.SEL
    bus.CYC := master.CYC
    bus.STB := master.STB
    bus.WE := master.WE
    bus.ADR := (master.ADR(19 downto 12) ## master.ADR(7 downto 0)).asUInt
    bus.DAT_MOSI := master.DAT_MOSI
    master.ACK := bus.ACK
    master.DAT_MISO := bus.DAT_MISO
    master
  }

  val common = VirtioConfigCommon(queueBits, numQueues, numFunctions)
  val notify_ = VirtioConfigNotify(queueBits)
  val isr = VirtioConfigISR()
  val device = VirtioConfigDeviceNet()
  val msiX = VirtioMsiX()

  io.queue_info_req >> common.io.queue_info_req
  io.queue_info_rsp << common.io.queue_info_rsp
  io.queue_enable := common.io.queue_enable

  io.queue_kick << notify_.io.queue_kick

  io.req << msiX.io.req
  io.msix_trigger >> msiX.io.trigger

  val decoder = WishboneDecoder(
    io.bus,
    List(
      (adapt(common.io.bus), new MaskMapping(0x00000, 0x00f00)),
      (adapt(notify_.io.bus), new MaskMapping(0x00100, 0x00f00)),
      (adapt(isr.io.bus), new MaskMapping(0x00200, 0x00f00)),
      (adapt(device.io.bus), new MaskMapping(0x00300, 0x00f00)),
      (adapt(msiX.io.bus_vec), new MaskMapping(0x00400, 0x00f00)),
      (adapt(msiX.io.bus_pba), new MaskMapping(0x00500, 0x00f00))
    )
  )
}
