package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping

case class VirtioConfigCommon() extends Component {
  val io = new Bundle {
    // 64B -> 16 DW -> 4 bit address
    val bus = slave(new Wishbone(WishboneConfig(4, 32, selWidth = 4)))
  }

  val isActive = io.bus.CYC & io.bus.STB
  val isWrite = io.bus.WE & io.bus.SEL.orR

  val device_feature_select = Reg(UInt(32 bits)) init U(0)
  val device_features = Vec(B"32'b10000000000101000", B"32'b10000000000000000000000001011011")
  // TODO: Relax?
  val mandatory_features = Vec(B"32'b0", B"32'b1000001")
  val driver_feature_select = Reg(UInt(32 bits)) init U(0)
  val driver_features = Vec.fill(2)(Reg(Bits(32 bits)) init B(0))
  val features_valid = (driver_features & mandatory_features) === mandatory_features

  val config_msix_vector = Reg(UInt(16 bits)) init U(0)
  val num_queues = U"16'd2"

  val device_status = Reg(Bits(8 bits)) init B(0)
  val config_generation = U"8'd0"
  val queue_select = Reg(UInt(16 bits)) init U(0)

  val queue_size = Vec.fill(2)(Reg(UInt(16 bits)) init U(1024))
  val queue_msix_vector = Vec.fill(2)(Reg(UInt(16 bits)) init U"16'xFFFF")
  val queue_enable = Vec.fill(2)(Reg(Bool()) init False)
  val queue_notify_off = B"16'x0000"
  val queue_desc = Vec.fill(2)(Reg(UInt(64 bits)) init U(0))
  val queue_driver = Vec.fill(2)(Reg(UInt(64 bits)) init U(0))
  val queue_device = Vec.fill(2)(Reg(UInt(64 bits)) init U(0))
  val queue_notif_config_data = B"16'x0000"
  val queue_reset = B"16'x0000"
  val admin_queue_index = B"16'x0000"
  val admin_queue_num = B"16'x0000"

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := False
  when (isActive) {
    io.bus.ACK := True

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
        io.bus.DAT_MISO := queue_select.asBits ## config_generation.asBits ## device_status.asBits
        when (isWrite && io.bus.SEL(0)) {
          device_status.assignFromBits(io.bus.DAT_MOSI(7 downto 0))
          when (!features_valid) { device_status(3) := False }
        }
        when (isWrite && io.bus.SEL(2)) {
          queue_select.assignFromBits(io.bus.DAT_MOSI(31 downto 16))
        }
      }
      is(U(6)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_msix_vector(0) ## queue_size(0) }
          is(U(1)) { io.bus.DAT_MISO := queue_msix_vector(1) ## queue_size(1) }
        }
        when (isWrite & io.bus.SEL(0)) {
          switch(queue_select) {
            is(U(0)) { queue_size(0) := io.bus.DAT_MOSI(15 downto 0).asUInt }
            is(U(1)) { queue_size(1) := io.bus.DAT_MOSI(15 downto 0).asUInt }
          }
        }
        when (isWrite & io.bus.SEL(2)) {
          switch(queue_select) {
            is(U(0)) { queue_msix_vector(0) := io.bus.DAT_MOSI(31 downto 16).asUInt }
            is(U(1)) { queue_msix_vector(1) := io.bus.DAT_MOSI(31 downto 16).asUInt }
          }
        }
      }
      is(U(7)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_notify_off ## Mux(queue_enable(0), U"16'x1", U"16'x0") }
          is(U(1)) { io.bus.DAT_MISO := queue_notify_off ## Mux(queue_enable(1), U"16'x1", U"16'x0") }
        }
        when (isWrite & io.bus.SEL(0)) {
          switch(queue_select) {
            is(U(0)) { queue_enable(0) := io.bus.DAT_MOSI(0) }
            is(U(1)) { queue_enable(1) := io.bus.DAT_MOSI(0) }
          }
        }
      }
      is(U(8)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_desc(0)(31 downto 0).asBits }
          is(U(1)) { io.bus.DAT_MISO := queue_desc(1)(31 downto 0).asBits }
        }
        when (isWrite) {
          switch(queue_select) {
            is(U(0)) { queue_desc(0)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
            is(U(1)) { queue_desc(1)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
          }
        }
      }
      is(U(9)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_desc(0)(63 downto 32).asBits }
          is(U(1)) { io.bus.DAT_MISO := queue_desc(1)(63 downto 32).asBits }
        }
        when (isWrite) {
          switch(queue_select) {
            is(U(0)) { queue_desc(0)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
            is(U(1)) { queue_desc(1)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
          }
        }
      }
      is(U(10)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_driver(0)(31 downto 0).asBits }
          is(U(1)) { io.bus.DAT_MISO := queue_driver(1)(31 downto 0).asBits }
        }
        when (isWrite) {
          switch(queue_select) {
            is(U(0)) { queue_driver(0)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
            is(U(1)) { queue_driver(1)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
          }
        }
      }
      is(U(11)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_driver(0)(63 downto 32).asBits }
          is(U(1)) { io.bus.DAT_MISO := queue_driver(1)(63 downto 32).asBits }
        }
        when (isWrite) {
          switch(queue_select) {
            is(U(0)) { queue_driver(0)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
            is(U(1)) { queue_driver(1)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
          }
        }
      }
      is(U(12)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_device(0)(31 downto 0).asBits }
          is(U(1)) { io.bus.DAT_MISO := queue_device(1)(31 downto 0).asBits }
        }
        when (isWrite) {
          switch(queue_select) {
            is(U(0)) { queue_device(0)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
            is(U(1)) { queue_device(1)(31 downto 0) := io.bus.DAT_MOSI.asUInt }
          }
        }
      }
      is(U(13)) {
        switch(queue_select) {
          is(U(0)) { io.bus.DAT_MISO := queue_device(0)(63 downto 32).asBits }
          is(U(1)) { io.bus.DAT_MISO := queue_device(1)(63 downto 32).asBits }
        }
        when (isWrite) {
          switch(queue_select) {
            is(U(0)) { queue_device(0)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
            is(U(1)) { queue_device(1)(63 downto 32) := io.bus.DAT_MOSI.asUInt }
          }
        }
      }
      is(U(14)) {
        io.bus.DAT_MISO := queue_reset ## queue_notif_config_data
      }
      is(U(15)) {
        io.bus.DAT_MISO := admin_queue_num ## admin_queue_index
      }
    }
  }
}

case class VirtioConfigNotify() extends Component {
  val io = new Bundle {
    // 4B -> 1 DW -> no address needed
    val bus = slave(new Wishbone(WishboneConfig(0, 32, selWidth = 4)))
  }

  io.bus.DAT_MISO := B(0)
  io.bus.ACK := io.bus.CYC & io.bus.STB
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

  val mac = B"48'xb2b3b4b5b6b7"
  val status = B"16'b01"  // VIRTIO_NET_S_LINK_UP
  val max_virtqueue_pairs = U"16'd1"
  val mtu = U"16'd9216"
  val speed = U"16'd40000"  // 40GbE
  val duplex = B"8'x01"  // Full duplex
  val rss_max_key_size = U"8'd0"
  val rss_max_indirection_table_length = U"16'd0"
  val supported_hash_types = B"32'd0"
  val supported_tunnel_types = B"32'd0"

  val bus = WishboneSlaveFactory(io.bus)
  bus.read(mac(31 downto 0), 0x0)
  bus.read(mac(47 downto 32), 0x1, 0)
  bus.read(status, 0x1, 16)
  bus.read(max_virtqueue_pairs, 0x2, 0)
  bus.read(mtu, 0x2, 16)
  bus.read(speed, 0x3)
  bus.read(duplex, 0x4, 0)
  bus.read(rss_max_key_size, 0x4, 8)
  bus.read(rss_max_indirection_table_length, 0x4, 16)
  bus.read(supported_hash_types, 0x5)
  bus.read(supported_tunnel_types, 0x6)
}

case class VirtioMsiXVec() extends Component {
  val io = new Bundle {
    // 16B per vector, 4 vectors -> 64B -> 16DW -> 4 bit address
    val bus = slave(new Wishbone(WishboneConfig(4, 32, selWidth = 4)))
  }

  val addr = Vec.fill(4)(Reg(UInt(64 bits)) init U(0))
  val data = Vec.fill(4)(Reg(UInt(32 bits)) init U(0))
  val mask = Vec.fill(4)(Reg(Bool()) init False)

  val bus = WishboneSlaveFactory(io.bus)
  for (i <- 0 until 4) {
    bus.readAndWrite(addr(i)(31 downto 0), 4*i+0)
    bus.readAndWrite(addr(i)(63 downto 32), 4*i+1)
    bus.readAndWrite(data(i), 4*i+2)
    bus.readAndWrite(mask(i), 4*i+3)
  }
}

case class VirtioMsiXPba() extends Component {
  val io = new Bundle {
    // 1 bit per vector, 16 vectors -> 2B -> 1DW -> no address needed
    val bus = slave(new Wishbone(WishboneConfig(0, 32, selWidth = 4)))
  }

  val pba = Reg(Bits(4 bits)) init B(0)

  io.bus.DAT_MISO := B"28'b0" ## pba
  io.bus.ACK := False

  when (io.bus.CYC & io.bus.STB) {
    when (io.bus.SEL(0)) {
      pba := io.bus.DAT_MOSI(3 downto 0)
    }
    io.bus.ACK := True
  }
}

case class VirtioConfig() extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(20, 32, selWidth = 4)))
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

  val common = VirtioConfigCommon()
  val notify_ = VirtioConfigNotify()
  val isr = VirtioConfigISR()
  val device = VirtioConfigDeviceNet()
  val msiXVec = VirtioMsiXVec()
  val msiXPba = VirtioMsiXPba()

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
