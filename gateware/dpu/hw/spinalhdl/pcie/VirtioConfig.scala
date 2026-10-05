package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping

case class QueueQueryChannel[T <: Data](queueBits: BitCount, dataType: HardType[T]) extends Bundle with IMasterSlave {
  val queue = UInt(queueBits)
  val valid = Bool()
  val ready = Bool()
  val data = dataType()

  def asMaster(): Unit = {
    out(queue, valid)
    in(data, ready)
  }

  def <>(that: QueueQueryChannel[T]): Unit = {
    this.valid <> that.valid
    this.queue <> that.queue
    this.ready <> that.ready
    this.data <> that.data
  }

  def setIdle(): this.type = {
    this.valid := False
    this.queue.assignDontCare()
    this
  }
}

case class VirtioConfigCommon(queueBits: BitCount, numQueues: Int) extends Component {
  val io = new Bundle {
    // 64B -> 16 DW -> 4 bit address
    val bus = slave(new Wishbone(WishboneConfig(4, 32, selWidth = 4)))

    val queue_size = slave(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_msix_vector = slave(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_desc = slave(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_driver = slave(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_device = slave(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_enable = out Bits(numQueues bits)
  }

  val isActive = io.bus.CYC & io.bus.STB
  val isWrite = io.bus.WE & io.bus.SEL.orR

  val device_feature_select = Reg(UInt(32 bits)) init U(0)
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
  val driver_feature_select = Reg(UInt(32 bits)) init U(0)
  val driver_features = Vec.fill(2)(Reg(Bits(32 bits)) init B(0))
  val features_valid = (driver_features & mandatory_features) === mandatory_features

  val config_msix_vector = Reg(UInt(16 bits)) init U"16'xFFFF"
  val num_queues = U(numQueues).resize(16 bits)

  val device_status = Reg(Bits(8 bits)) init B(0)
  val config_generation = U"8'd0"
  val queue_select_reg = Reg(UInt(16 bits)) init U(0)

  val queue_select = queue_select_reg.resize(BigInt(numQueues-1).bitLength)
  val queue_select_valid = queue_select_reg < numQueues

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
  io.queue_size.ready := RegNext(io.queue_size.valid)
  io.queue_size.data := queue_size.readSync(io.queue_size.queue)
  io.queue_msix_vector.ready := RegNext(io.queue_msix_vector.valid)
  io.queue_msix_vector.data := queue_msix_vector.readSync(io.queue_msix_vector.queue)
  io.queue_desc.ready := RegNext(io.queue_desc.valid)
  io.queue_desc.data := (queue_desc_hi.readSync(io.queue_desc.queue) ## queue_desc_lo.readSync(io.queue_desc.queue)).asUInt
  io.queue_driver.ready := RegNext(io.queue_driver.valid)
  io.queue_driver.data := (queue_driver_hi.readSync(io.queue_driver.queue) ## queue_driver_lo.readSync(io.queue_driver.queue)).asUInt
  io.queue_device.ready := RegNext(io.queue_device.valid)
  io.queue_device.data := (queue_device_hi.readSync(io.queue_device.queue) ## queue_device_lo.readSync(io.queue_device.queue)).asUInt

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := False
  when (isActive) {
    io.bus.ACK := True

    // General fields
    switch (io.bus.ADR) {
      is(U(0)) {
        io.bus.DAT_MISO := device_feature_select.asBits
        when (isWrite) { device_feature_select.assignFromBits(io.bus.DAT_MOSI) }
      }
      is(U(1)) {
        switch(device_feature_select) {
          is(U(0)) { io.bus.DAT_MISO := device_features(0) }
          is(U(1)) { io.bus.DAT_MISO := device_features(1) }
        }
      }
      is(U(2)) {
        io.bus.DAT_MISO := driver_feature_select.asBits
        when (isWrite) { driver_feature_select.assignFromBits(io.bus.DAT_MOSI) }
      }
      is(U(3)) {
        switch(driver_feature_select) {
          is(U(0)) { io.bus.DAT_MISO := driver_features(0) }
          is(U(1)) { io.bus.DAT_MISO := driver_features(1) }
        }
        when (isWrite) {
          switch(driver_feature_select) {
            is(U(0)) { driver_features(0) := io.bus.DAT_MOSI }
            is(U(1)) { driver_features(1) := io.bus.DAT_MOSI }
          }
        }
      }
      is(U(4)) {
        io.bus.DAT_MISO := num_queues.asBits ## config_msix_vector.asBits
        when (isWrite && io.bus.SEL(0)) { config_msix_vector.assignFromBits(io.bus.DAT_MOSI(15 downto 0)) }
      }
      is(U(5)) {
        io.bus.DAT_MISO := queue_select_reg.asBits ## config_generation.asBits ## device_status.asBits
        when (isWrite && io.bus.SEL(0)) {
          device_status.assignFromBits(io.bus.DAT_MOSI(7 downto 0))
          when (!features_valid) { device_status(3) := False }
        }
        when (isWrite && io.bus.SEL(2)) {
          queue_select_reg.assignFromBits(io.bus.DAT_MOSI(31 downto 16))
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
    when (queue_select_valid) {
      switch (io.bus.ADR) {
        is(U(6)) {
          val queue_size_read = queue_size.readWriteSync(queue_select, io.bus.DAT_MOSI(15 downto 0).asUInt, True, ConditionalContext.isTrue() & isWrite & io.bus.SEL(0), duringWrite = doRead)
          val queue_msix_vector_read = queue_msix_vector.readWriteSync(queue_select, io.bus.DAT_MOSI(31 downto 16).asUInt, True, ConditionalContext.isTrue() & isWrite & io.bus.SEL(2), duringWrite = doRead)
          io.bus.DAT_MISO := queue_msix_vector_read ## queue_size_read
        }
        is(U(7)) {
          io.bus.DAT_MISO := queue_notify_off ## Mux(queue_enable(queue_select), U"16'x1", U"16'x0")
          when (isWrite & io.bus.SEL(0)) {
            queue_enable(queue_select) := io.bus.DAT_MOSI(0)
          }
        }
        is(U(8)) {
          io.bus.DAT_MISO := queue_desc_lo.readWriteSync(queue_select, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(9)) {
          io.bus.DAT_MISO := queue_desc_hi.readWriteSync(queue_select, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(10)) {
          io.bus.DAT_MISO := queue_driver_lo.readWriteSync(queue_select, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(11)) {
          io.bus.DAT_MISO := queue_driver_hi.readWriteSync(queue_select, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(12)) {
          io.bus.DAT_MISO := queue_device_lo.readWriteSync(queue_select, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
        is(U(13)) {
          io.bus.DAT_MISO := queue_device_hi.readWriteSync(queue_select, io.bus.DAT_MOSI.asUInt, True, ConditionalContext.isTrue() && isWrite).asBits
        }
      }
    }
  }
}

case class VirtioConfigNotify(queueBits: BitCount) extends Component {
  val io = new Bundle {
    // 4B -> 1 DW -> no address needed
    val bus = slave(new Wishbone(WishboneConfig(0, 32, selWidth = 4)))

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
    val bus = slave(new Wishbone(WishboneConfig(0, 32, selWidth = 4)))
  }

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := io.bus.CYC & io.bus.STB
}

case class VirtioConfigDeviceNet() extends Component {
  val io = new Bundle {
    // 28B -> 7 DW -> 3 bit address
    val bus = slave(new Wishbone(WishboneConfig(3, 32, selWidth = 4)))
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

    switch (io.bus.ADR) {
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

case class VirtioMsiXVec() extends Component {
  val io = new Bundle {
    // 16B per vector, 4 vectors -> 64B -> 16DW -> 4 bit address
    val bus = slave(new Wishbone(WishboneConfig(4, 32, selWidth = 4)))
  }

  val addr = Vec.fill(4)(Reg(UInt(64 bits)) init U(0))
  val data = Vec.fill(4)(Reg(Bits(32 bits)) init B(0))
  val mask = Vec.fill(4)(Reg(Bool()) init False)

  val isActive = io.bus.CYC & io.bus.STB
  val isWrite = io.bus.WE & io.bus.SEL.orR
  val field = io.bus.ADR(1 downto 0)
  val vector = io.bus.ADR(3 downto 2)
  io.bus.DAT_MISO := B(0)
  io.bus.ACK := False
  when (isActive) {
    io.bus.ACK := True
    switch (field) {
      is(U(0)) {
        io.bus.DAT_MISO := addr(vector)(31 downto 0).asBits
        when (isWrite) { addr(vector)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
      }
      is(U(1)) {
        io.bus.DAT_MISO := addr(vector)(63 downto 32).asBits
        when (isWrite) { addr(vector)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
      }
      is(U(2)) {
        io.bus.DAT_MISO := data(vector)
        when (isWrite) { data(vector) := io.bus.DAT_MOSI }
      }
      is(U(3)) {
        io.bus.DAT_MISO := B"31'b0" ## mask(vector)
        when (isWrite) { mask(vector) := io.bus.DAT_MOSI(0) }
      }
    }
  }
}

case class VirtioMsiXPba() extends Component {
  val io = new Bundle {
    // 1 bit per vector, 16 vectors -> 2B -> 1DW -> no address needed
    val bus = slave(new Wishbone(WishboneConfig(0, 32, selWidth = 4)))
  }

  val pba = Reg(Bits(4 bits)) init B(0)

  io.bus.DAT_MISO := pba.resized
  io.bus.ACK := False

  when (io.bus.CYC & io.bus.STB) {
    when (io.bus.SEL(0)) {
      pba := io.bus.DAT_MOSI.resized
    }
    io.bus.ACK := True
  }
}

case class VirtioConfig(queueBits: BitCount, numQueues: Int) extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(20, 32, selWidth = 4)))

    val queue_size = slave(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_msix_vector = slave(QueueQueryChannel(queueBits, UInt(16 bits)))
    val queue_desc = slave(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_driver = slave(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_device = slave(QueueQueryChannel(queueBits, UInt(64 bits)))
    val queue_enable = out Bits(numQueues bits)

    val queue_kick = master Flow(UInt(queueBits))
  }

  def adapt(bus: Wishbone): Wishbone = {
    // TODO: Pass through function (as-is, we could also just use connectTo())
    val master = new Wishbone(io.bus.config)
    bus.SEL := master.SEL
    bus.CYC := master.CYC
    bus.STB := master.STB
    bus.WE := master.WE
    bus.ADR := master.ADR.resized
    bus.DAT_MOSI := master.DAT_MOSI
    master.ACK := bus.ACK
    master.DAT_MISO := bus.DAT_MISO
    master
  }

  val common = VirtioConfigCommon(queueBits, numQueues)
  val notify_ = VirtioConfigNotify(queueBits)
  val isr = VirtioConfigISR()
  val device = VirtioConfigDeviceNet()
  val msiXVec = VirtioMsiXVec()
  val msiXPba = VirtioMsiXPba()

  io.queue_size <> common.io.queue_size
  io.queue_msix_vector <> common.io.queue_msix_vector
  io.queue_desc <> common.io.queue_desc
  io.queue_driver <> common.io.queue_driver
  io.queue_device <> common.io.queue_device
  io.queue_enable := common.io.queue_enable

  io.queue_kick << notify_.io.queue_kick

  val decoder = WishboneDecoder(
    io.bus,
    List(
      (adapt(common.io.bus), new MaskMapping(0x00000, 0x00f00)),
      (adapt(notify_.io.bus), new MaskMapping(0x00100, 0x00f00)),
      (adapt(isr.io.bus), new MaskMapping(0x00200, 0x00f00)),
      (adapt(device.io.bus), new MaskMapping(0x00300, 0x00f00)),
      (adapt(msiXVec.io.bus), new MaskMapping(0x00400, 0x00f00)),
      (adapt(msiXPba.io.bus), new MaskMapping(0x00500, 0x00f00))
    )
  )
}
