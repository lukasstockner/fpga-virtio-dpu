package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.wishbone._
import spinal.lib.fsm._

case class MsiXTrigger(s: Settings) extends Bundle {
  val vector = UInt(s.msiXVectorBits)
  val func = UInt(s.funcBits)
}

case class MsiXVector() extends Bundle {
  val addr = UInt(64 bits)
  val data = UInt(32 bits)
}

case class VirtioMsiX(s: Settings) extends Component {
  val io = new Bundle {
    val bus = slave(new Wishbone(WishboneConfig(20, 32, selWidth = 4)))

    val trigger = slave Flow(MsiXTrigger(s))

    val req = master Stream (Fragment(TLP(TLP_RQ_User())))
  }

  io.req.setIdle()

  val isActive = io.bus.CYC & io.bus.STB
  val isWrite = io.bus.WE & io.bus.SEL.orR
  io.bus.DAT_MISO := B(0)
  io.bus.ACK := RegNext(isActive) // Delay due to sync mem read, see VirtioConfig

  val function = io.bus.ADR(19 downto 12)
  val cap = io.bus.ADR(11 downto 8)
  val funcValid = function < U(s.numFunctions)

  val totalVectors = s.numFunctions * s.msiXVectors
  val infos = Mem(MsiXVector(), totalVectors)
  val mask = Reg(Bits(totalVectors bits)) init Bits(totalVectors bits).setAll()
  val pba = Reg(Bits(totalVectors bits)) init B(0)

  when (isActive && funcValid && cap === 4) {
    val vector = io.bus.ADR(7 downto 2).resize(s.msiXVectorBits)
    val field = io.bus.ADR(1 downto 0)

    val vectorIndex = (function.resize(s.funcBits) ## vector).asUInt
    val info_write = MsiXVector()
    info_write.addr := (io.bus.DAT_MOSI ## io.bus.DAT_MOSI).asUInt
    info_write.data := io.bus.DAT_MOSI.asUInt
    // Maps field indices to byte positions in MsiXVector
    val info_mask = List(0, 1, 2).map{case idx => Mux(field === idx, io.bus.SEL, B"4'b0")}.asBits()
    val info = infos.readWriteSync(vectorIndex, info_write, ConditionalContext.isTrue(), isWrite, info_mask)

    io.bus.DAT_MISO := field.mux(
      0 -> info.addr(31 downto 0).asBits,
      1 -> info.addr(63 downto 32).asBits,
      2 -> info.data.asBits,
      3 -> B"31'b0" ## mask(vectorIndex),
    )

    when (isWrite && field === 3 && io.bus.SEL(0)) {
      mask(vectorIndex) := io.bus.DAT_MOSI(0)
    }
  } elsewhen (isActive && funcValid && cap === 5 && io.bus.ADR(7 downto 0) === 0) {
    val func_pba = pba.subdivideIn(s.msiXVectors bits)(function.resize(s.funcBits))
    io.bus.DAT_MISO := func_pba.resized
    when (isWrite) {
      val mask = (io.bus.SEL(3) #* 8) ## (io.bus.SEL(2) #* 8) ## (io.bus.SEL(1) #* 8) ## (io.bus.SEL(0) #* 8)
      func_pba := ((func_pba.resized & ~mask) | (io.bus.DAT_MOSI & mask)).resized
    }
  }

  // Make sure we handle triggers even while sending another interrupt.
  when (io.trigger.fire) {
    pba(io.trigger.payload.asBits.asUInt) := True
  }

  // Interrupts may be deferred while the vector is masked, and must be send once the vector is unmasked.
  // Therefore, whenever we have pending & ~mask, we want to send an interrupt.
  // This is also a convenient way to handle incoming interrupt triggers while we're busy sending another -
  // just set PBA, so we'll do it later.
  val pending = pba.asBits & ~mask.asBits

  val sender = new StateMachine {
    val vector = Reg(MsiXTrigger(s))
    val infoAddr = CombInit(vector.asBits)
    val info = infos.readSync(infoAddr.asUInt, True)

    // Entry point state: Wait for an interrupt to be pending.
    val idle = new State with EntryPoint {
      whenIsActive {
        when (pending.orR) {
          val selected = OHToUInt(OHMasking.first(pending))
          vector.assignFromBits(selected.asBits)
          infoAddr := selected.asBits
          pba(selected) := False
          goto(sendHeader)
        }
      }
    }
    // Send the first fragment of the MSI-X write (contains the header).
    val sendHeader = new State {
      whenIsActive {
        val desc = PcieRQDescriptor()
        desc.addressType := B"2'b00"
        desc.addressDW := info.addr(63 downto 2)
        desc.dwordCount := U(1)
        desc.reqType := B"4'b0001"
        desc.poisoned := False
        desc.requesterFunc := vector.func.resized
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
        io.req.payload.fragment.data := B"96'b0" ## info.data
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
