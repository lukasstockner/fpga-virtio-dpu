package spinalhdl.pcie

import spinalhdl.ip._
import spinalhdl.WishboneUtils._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.misc.MaskMapping
import spinal.lib.fsm._

case class VirtioQueueInfo() extends Bundle {
  val enabled = Bool()
  val size = UInt(16 bits)
  val msix_vector = UInt(16 bits)
  val desc = UInt(64 bits)
  val driver = UInt(64 bits)
  val device = UInt(64 bits)
  val func = UInt(8 bits)
}

case class VirtioFunctionConfig(s: Settings) extends Bundle {
  val device_features = Vec.fill(2)(Reg(Bits(32 bits)))
  val mandatory_features = Vec.fill(2)(Reg(Bits(32 bits)))

  // Holds which device/driver feature range is currently exposed to the driver.
  // Only 0 and 1 are valid, but we hold the full 32-bit value just in case.
  val device_feature_select = Reg(UInt(32 bits)) init 0
  val driver_feature_select = Reg(UInt(32 bits)) init 0

  // Which features the driver has selected.
  val driver_features = Vec.fill(2)(Reg(Bits(32 bits)) init 0)

  // Whether the drivers' feature selection is valid.
  val features_valid = (driver_features & mandatory_features) === mandatory_features

  // How many queues the function has (read-only for driver).
  val num_queues = Reg(UInt(16 bits)) init 2

  // The current status of the device.
  val device_status = Reg(Bits(8 bits)) init 0

  // The current generation of the device-specific configuration.
  val config_generation = U"8'd0"
  // Which MSI-X vector is used for config updates (0xFFFF means no vector).
  val config_msix_vector = Reg(UInt(16 bits)) init 0xFFFF

  // Which queue is exposed to the driver.
  val queue_select = Reg(UInt(16 bits)) init 0

  // The maximum advertised queue size.
  val queue_max_size = Reg(UInt(16 bits)) init s.queueSize

  // Offset into the global queue list (not exposed to the driver).
  val queue_offset = Reg(UInt(s.queueBits))
  // Global index of the selected queue.
  val selected_queue = queue_offset + queue_select.resize(s.queueBits)
  // Whether the selected queue is valid.
  val queue_select_valid = queue_select < num_queues
}

case class VirtioQueueConfig(s: Settings) extends Bundle {
  val size = UInt(16 bits)
  val msix_vector = UInt(16 bits)
  val desc = UInt(64 bits)
  val driver = UInt(64 bits)
  val device = UInt(64 bits)
}

case class VirtioConfig(s: Settings) extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(20, 32, selWidth = 4)))

    val queue_info_req = slave Stream (UInt(s.queueBits))
    val queue_info_rsp = master Stream (VirtioQueueInfo())

    val queue_kick = master Flow(UInt(s.queueBits))

    val func_reset = slave Stream (UInt(s.funcBits))
    val queue_reset = master Stream (UInt(s.queueBits))

    val soc_bus = slave(new Wishbone(WishboneConfig(16, 32, 4)))
  }

  io.queue_kick.setIdle()
  io.queue_reset.setIdle()

  val wb_info_bus = new Wishbone(io.soc_bus.config)
  val wb_config_bus = new Wishbone(io.soc_bus.config)
  WishboneDecoder(io.soc_bus, List(
    (wb_info_bus, MaskMapping(0x5000, 0xf000)),
    (wb_config_bus, MaskMapping(0x6000, 0xe000)),
  ))
  val info_bus = WishboneSlaveFactory(wb_info_bus.adapt(WishboneConfig(12, 32, 4), true, false))

  // Contains the device configuration of each function.
  val function_infos = Vec.fill(s.numFunctions)(VirtioFunctionConfig(s))
  val function_reset_pending = Reg(Bits(s.numFunctions bits))
  function_reset_pending init ((1 << s.numFunctions) - 1)
  function_infos.zipWithIndex.foreach {
    case (info, idx) => {
      info.num_queues init 2
      info.queue_offset init U(2*idx)

      // VIRTIO_NET_F_MTU(3)
      // VIRTIO_NET_F_MAC (5)
      // VIRTIO_NET_F_STATUS (16)
      info.device_features(0) init B"32'b10000000000101000"
      // VIRTIO_F_VERSION_1(32)
      // VIRTIO_F_ACCESS_PLATFORM(33)
      // VIRTIO_F_RING_PACKED(34)
      // VIRTIO_F_IN_ORDER(35)
      // VIRTIO_F_ORDER_PLATFORM(36)
      // VIRTIO_F_SR_IOV(37)
      // VIRTIO_F_NOTIFICATION_DATA(38)
      // VIRTIO_NET_F_SPEED_DUPLEX(63)
      info.device_features(1) init B"32'b10000000000000000000000001111111"
      info.mandatory_features(0) init B"32'b0"
      // VIRTIO_F_VERSION_1(32)
      // VIRTIO_F_RING_PACKED(34)
      info.mandatory_features(1) init B"32'b101"

      info_bus.readAndWrite(address = 64*idx + 0, that = info.device_features(0))
      info_bus.readAndWrite(address = 64*idx + 4, that = info.device_features(1))
      info_bus.readAndWrite(address = 64*idx + 8, that = info.mandatory_features(0))
      info_bus.readAndWrite(address = 64*idx + 12, that = info.mandatory_features(1))
      info_bus.readAndWrite(address = 64*idx + 16, that = info.driver_features(0))
      info_bus.readAndWrite(address = 64*idx + 20, that = info.driver_features(1))
      info_bus.readAndWrite(address = 64*idx + 24, that = info.num_queues)
      info_bus.readAndWrite(address = 64*idx + 24, that = info.queue_offset, bitOffset = 16)
      info_bus.readAndWrite(address = 64*idx + 28, that = info.device_status)
      info_bus.readAndWrite(address = 64*idx + 28, that = info.config_generation, bitOffset = 8)
      info_bus.readAndWrite(address = 64*idx + 28, that = info.config_msix_vector, bitOffset = 16)
      info_bus.readAndWrite(address = 64*idx + 32, that = info.queue_max_size)
    }
  }

  // Mark functions for reset when requested, wait until done.
  val waitingForReset = Reg(Bool) init False setWhen(io.func_reset.valid) clearWhen(io.func_reset.ready)
  val funcBeingReset = Reg(UInt(s.funcBits))
  when (io.func_reset.valid && !waitingForReset) {
    funcBeingReset := io.func_reset.payload
    function_reset_pending(io.func_reset.payload) := True
  }
  io.func_reset.ready := waitingForReset && !function_reset_pending(funcBeingReset)

  // Note on the timing here:
  // The reads are synchronous, so it takes a clock cycle for newly written data to appear, or for the
  // correct data to appear after changing the selected queue.
  // This is not a concern for the Wishbone bus, since it will never read and write in the same cycle.
  // For the `QueueQueryChannel`s, it means we need to delay assertion of `ready` by one cycle to match
  // the data pipeline delay.

  // Which function each queue belongs to (kept in sync by the function reset logic).
  val queue_function = Vec.fill(s.numQueues)(Reg(UInt(s.funcBits)) init 0)
  // Whether each queue is enabled (not part of queue_info for faster access).
  val queue_enable = Reg(Bits(s.numQueues bits)) init B(0)
  // Contains the queue configuration for each queue.
  val queue_infos = Mem(VirtioQueueConfig(s), s.numQueues)

  // Constant fields for the queue configurations.
  val queue_notify_off = B"16'x0000"
  val queue_notif_config_data = B"16'x0000"
  val queue_reset = B"16'x0000"
  val admin_queue_index = B"16'x0000"
  val admin_queue_num = B"16'x0000"

  // Provide queue info to other modules.
  val queue_info_channel = new Area {
    val queueReg = Reg(UInt(s.queueBits))
    val queue = CombInit(queueReg)
    val info = queue_infos.readSync(queue)

    val inFlight = Reg(Bool) init False clearWhen(io.queue_info_rsp.fire) setWhen(io.queue_info_req.fire)
    io.queue_info_req.ready := !inFlight || io.queue_info_rsp.fire // Shortcut if we're responding this cycle
    when (io.queue_info_req.fire) {
      queue := io.queue_info_req.payload
      queueReg := io.queue_info_req.payload
    }

    io.queue_info_rsp.valid := inFlight
    io.queue_info_rsp.payload.enabled := queue_enable(queueReg)
    io.queue_info_rsp.payload.size := info.size
    io.queue_info_rsp.payload.msix_vector := info.msix_vector
    io.queue_info_rsp.payload.desc := info.desc
    io.queue_info_rsp.payload.driver := info.driver
    io.queue_info_rsp.payload.device := info.device
    io.queue_info_rsp.payload.func := queue_function(queueReg).resize(8 bits)
  }

  val queue_info_port = new Area {
    val write = VirtioQueueConfig(s).assignDontCare()
    // Maps field indices to byte positions in VirtioQueueConfig
    val write_mask = Bits(14 bits).assignDontCare()
    val addr = UInt(s.queueBits).assignDontCare()
    val write_en = Bool().assignDontCare()

    val active_bus = Bool()
    val active_reset = Bool()

    active_bus := False
    active_reset := False
    val read = queue_infos.readWriteSync(addr, write, active_bus || active_reset, write_en, write_mask)
  }

  val device_config = Mem(Bits(32 bits), 32 * s.numFunctions)
  val wb_config_bus_active = wb_config_bus.CYC && wb_config_bus.STB && !wb_config_bus.ACK
  wb_config_bus.DAT_MISO := device_config.readWriteSync(wb_config_bus.ADR(12 downto 0).resized, wb_config_bus.DAT_MOSI, wb_config_bus_active, wb_config_bus.WE, wb_config_bus.SEL)
  wb_config_bus.ACK := RegNext(wb_config_bus_active)

  def funcDefaultConfig(i: Int): Array[BigInt] = {
    Array((BigInt(0xb5b4) << 16) | 0xb3b2, 0x000100b6 | (i << 8), (9216 << 16) | 0x0001, 40000, 0x00000001, 0x0, 0x0)
  }
  device_config.initBigInt((0 until s.numFunctions).map(funcDefaultConfig(_).padTo(32, BigInt(0))).flatten)

  // Handle the IO bus.
  val bus = new Area {
    val isActive = io.bus.CYC & io.bus.STB
    val isWrite = io.bus.WE & io.bus.SEL.orR
    io.bus.DAT_MISO := B(0)
    // Because we read the queue info synchronously from a memory, we need to wait
    // a cycle for it to be valid.
    // Other fields will be set immediately, but since the bus will hold the address
    // until we ACK it, that's not an issue.
    io.bus.ACK := RegNext(isActive)

    val function = io.bus.ADR(19 downto 12)
    val cap = io.bus.ADR(11 downto 8)
    val field = io.bus.ADR(7 downto 0)
    val funcValid = function < U(s.numFunctions)
    val funcInfo = function_infos(function.resize(s.funcBits))
    when (isActive && funcValid && cap === 0) {
      // VIRTIO_PCI_CAP_COMMON_CFG region.
      queue_info_port.active_bus := True
      queue_info_port.addr := funcInfo.selected_queue
      queue_info_port.write_en := isWrite

      // Handle reads
      io.bus.DAT_MISO := field.mux(
        default -> B(0),
        // Per-function fields
        0 -> funcInfo.device_feature_select.asBits,
        1 -> funcInfo.device_feature_select.mux(
          0 -> funcInfo.device_features(0),
          1 -> funcInfo.device_features(1),
          default -> B(0),
        ),
        2 -> funcInfo.driver_feature_select.asBits,
        3 -> funcInfo.driver_feature_select.mux(
          0 -> funcInfo.driver_features(0),
          1 -> funcInfo.driver_features(1),
          default -> B(0),
        ),
        4 -> funcInfo.num_queues ## funcInfo.config_msix_vector,
        5 -> funcInfo.queue_select ## funcInfo.config_generation ## funcInfo.device_status,
        14 -> queue_reset ## queue_notif_config_data,
        15 -> admin_queue_num ## admin_queue_index,
        // Per-queue fields
        6 -> queue_info_port.read.msix_vector ## queue_info_port.read.size,
        7 -> queue_notify_off ## B"15'b0" ## queue_enable(funcInfo.selected_queue),
        8 -> queue_info_port.read.desc(31 downto 0).asBits,
        9 -> queue_info_port.read.desc(63 downto 32).asBits,
        10 -> queue_info_port.read.driver(31 downto 0).asBits,
        11 -> queue_info_port.read.driver(63 downto 32).asBits,
        12 -> queue_info_port.read.device(31 downto 0).asBits,
        13 -> queue_info_port.read.device(63 downto 32).asBits,
      )

      // Handle function writes
      when (!isWrite) {
        // Nothing to do
      } elsewhen (field === 0) {
        funcInfo.device_feature_select := io.bus.DAT_MOSI.asUInt
      } elsewhen (field === 2) {
        funcInfo.driver_feature_select := io.bus.DAT_MOSI.asUInt
      } elsewhen (field === 3 && funcInfo.driver_feature_select === 0) {
        funcInfo.driver_features(0) := io.bus.DAT_MOSI
      } elsewhen (field === 3 && funcInfo.driver_feature_select === 1) {
        funcInfo.driver_features(1) := io.bus.DAT_MOSI
      } elsewhen (field === 4 && io.bus.SEL(0)) {
        funcInfo.config_msix_vector := io.bus.DAT_MOSI(15 downto 0).asUInt
      } elsewhen (field === 5 && io.bus.SEL(0)) {
        when (io.bus.DAT_MOSI(7 downto 0) === B(0)) {
          funcInfo.device_status := B"8'x40"
          function_reset_pending(function.resize(s.funcBits)) := True
        } otherwise {
          funcInfo.device_status := io.bus.DAT_MOSI(7 downto 0)
        }
        // Reject FEATURES_OK if they aren't.
        when (!funcInfo.features_valid) {
          funcInfo.device_status(3) := False
        }
      } elsewhen (field === 5 && io.bus.SEL(2)) {
        funcInfo.queue_select := io.bus.DAT_MOSI(31 downto 16).asUInt
      } elsewhen (field === 7 && io.bus.SEL(0)) {
        queue_enable(funcInfo.selected_queue) := io.bus.DAT_MOSI(0)
      }

      // Handle queue writes
      queue_info_port.write.size := io.bus.DAT_MOSI(15 downto 0).asUInt
      queue_info_port.write.msix_vector := io.bus.DAT_MOSI(31 downto 16).asUInt
      queue_info_port.write.desc := (io.bus.DAT_MOSI ## io.bus.DAT_MOSI).asUInt
      queue_info_port.write.driver := (io.bus.DAT_MOSI ## io.bus.DAT_MOSI).asUInt
      queue_info_port.write.device := (io.bus.DAT_MOSI ## io.bus.DAT_MOSI).asUInt
      // Per Virtio spec, field access must be in native size, so we don't need to care
      // about byte-level selects here.
      queue_info_port.write_mask(0) := field === 6 && io.bus.SEL(0)
      queue_info_port.write_mask(1) := field === 6 && io.bus.SEL(2)
      queue_info_port.write_mask(13 downto 2).subdivideIn(2 bits) := Vec((8 to 13).map(i => (field === U(i)) #* 2))
    } elsewhen (isActive && funcValid && cap === 1) {
      // VIRTIO_PCI_CAP_NOTIFY_CFG region.
      // Might be 2- or 4-byte, depending on whether VIRTIO_F_NOTIFICATION_DATA was negotiated.
      // Can just check io.bus.SEL here to find out, but we don't use the extended data anyways at the moment.
      io.queue_kick.valid := isWrite && field === U(0)
      io.queue_kick.payload := funcInfo.queue_offset + io.bus.DAT_MOSI.asUInt.resize(s.queueBits)
    } elsewhen (isActive && funcValid && cap === 2) {
      // VIRTIO_PCI_CAP_ISR_CFG region.
      // Nothing to do here.
    } elsewhen (isActive && funcValid && cap === 3 && field < 32) {
      // VIRTIO_PCI_CAP_DEVICE_CFG region.
      io.bus.DAT_MISO := device_config.readSync((function.resize(s.funcBits) ## field(4 downto 0)).asUInt, ConditionalContext.isTrue)
    }
  }

  val device_reset = new StateMachine {
    val func = Reg(UInt(s.funcBits))
    val idle: State = new State with EntryPoint {
      whenIsActive {
        when (function_reset_pending.orR) {
          func := OHToUInt(OHMasking.first(function_reset_pending))
          goto(resetFunc)
        }
      }
    }
    val queue = Reg(UInt(s.queueBits))
    val resetFunc = new State {
      whenIsActive {
        function_infos(func).device_feature_select := U"32'd0"
        function_infos(func).driver_feature_select := U"32'd0"
        function_infos(func).driver_features.foreach(_ := B"32'b0")
        function_infos(func).device_status := B"8'x40"
        function_infos(func).config_msix_vector := U"16'xFFFF"
        function_infos(func).queue_select := U"16'd0"
        function_reset_pending(func) := True
        queue := function_infos(func).queue_offset
        goto(resetQueueStream)
      }
    }
    val resetQueueStream = new State {
      whenIsActive {
        queue_enable(queue) := False
        io.queue_reset.payload := queue
        io.queue_reset.valid := True
        when (io.queue_reset.fire) {
          goto(resetQueueInfo)
        }
      }
    }
    val resetQueueInfo: State = new State {
      whenIsActive {
        queue_function(queue) := func
        // Bus access has priority.
        when (!queue_info_port.active_bus) {
          queue_info_port.active_reset := True
          queue_info_port.addr := queue
          queue_info_port.write_en := True
          queue_info_port.write_mask.setAll()
          queue_info_port.write.size := function_infos(func).queue_max_size
          queue_info_port.write.msix_vector := U"16'xFFFF"
          queue_info_port.write.desc := U"64'x0"
          queue_info_port.write.device := U"64'x0"
          queue_info_port.write.driver := U"64'x0"

          val nextQueue = queue + 1
          when (nextQueue === function_infos(func).queue_offset + function_infos(func).num_queues.resize(s.queueBits)) {
            // We're done.
            function_infos(func).device_status := B"8'x00"
            function_reset_pending(func) := False
            goto(idle)
          } otherwise {
            queue := nextQueue
            goto(resetQueueStream)
          }
        }
      }
    }
  }
}
