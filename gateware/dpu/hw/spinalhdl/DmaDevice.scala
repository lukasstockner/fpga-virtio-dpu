package spinalhdl

import spinalhdl._
import spinalhdl.pcie._
import spinalhdl.WishboneUtils._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.bus.wishbone._
import spinal.lib.bus.amba4.axilite._

case class DmaDevice(pcieS: pcie.Settings) extends Component {
  val io = new Bundle {
    val queue_ready = in port Bits(pcieS.numQueues bits)
    val complete_cmd = master Stream (MessageCompleteCmd(pcieS))

    // Channel to read message data
    val read_req = master Stream (MessageReadReq(pcieS))
    val read_rsp = slave Stream (Fragment(Bits(128 bits)))

    // Channel to write message data
    val write_cmd = master Stream(Fragment(MessageWriteCmd(pcieS)))

    // Channel to resolve queue numbers to message info
    val message_req = master Stream(UInt(pcieS.queueBits))
    val message_rsp = slave Stream(MessageInfo(pcieS))

    val soc_bus = slave(new Wishbone(WishboneConfig(16, 32, 4)))
    val dma_bus = master(AxiLite4(AxiLite4Config(32, 32)))
  }

  io.write_cmd.setIdle()
  io.read_req.setIdle()
  io.read_rsp.setBlocked()
  io.message_req.setIdle()
  io.message_rsp.setBlocked()
  io.complete_cmd.setIdle()

  io.dma_bus.aw.setIdle()
  io.dma_bus.w.setIdle()
  io.dma_bus.b.freeRun()
  io.dma_bus.r.setBlocked()

  val bus = WishboneSlaveFactory(io.soc_bus.adapt(WishboneConfig(12, 32, 4), true, false))

  val waitingForSoC = Reg(Bits(pcieS.numQueues bits)) init 0
  bus.read(address = 0, that = Mux(waitingForSoC.orR, OHToUInt(OHMasking.first(waitingForSoC)).resized, U"32'xFFFFFFFF"))
  val waitingForComplete = Reg(Bits(pcieS.numQueues bits)) init 0
  val completeFlow = bus.createAndDriveFlow(address = 0, dataType = UInt(pcieS.queueBits))
  when (completeFlow.fire) {
    waitingForSoC(completeFlow.payload) := False
    waitingForComplete(completeFlow.payload) := True
  }

  val dmaAddrs = Vec.fill(pcieS.numQueues)(Reg(UInt(32 bits)) init 0)
  dmaAddrs.zipWithIndex.foreach { case (addr, i) => bus.readAndWrite(address = 4*i + 4, that = addr)}

  val queueEnabled = dmaAddrs.map(_.orR).asBits

  val awDone = Reg(Bool) setWhen(io.dma_bus.aw.fire)
  val wDone = Reg(Bool) setWhen(io.dma_bus.w.fire)
  val pendingWriteCompletions = Counter.both(1 << 10) // Up to 1024 in-flight writes should be plenty
  when (io.dma_bus.w.fire) {
    pendingWriteCompletions.increment()
  }
  when (io.dma_bus.b.fire) {
    pendingWriteCompletions.decrement()
  }

  val push = new StateMachine {
    val queueReg = Reg(UInt(pcieS.queueBits))
    val queue = CombInit(queueReg)
    queueReg := queue

    val info = RegNextWhen(io.message_rsp.payload, io.message_rsp.fire)
    val idle: State = new State with EntryPoint {
      whenIsActive {
        val pending = io.queue_ready & queueEnabled & ~waitingForSoC & ~waitingForComplete
        when (pending.orR) {
          queue := OHToUInt(OHMasking.first(pending))
          io.message_req.valid := True
          io.message_req.payload := queue
          when (io.message_req.fire) {
            goto(waitForInfo)
          } otherwise {
            goto(waitForInfoReq)
          }
        }
      }
    }
    val waitForInfoReq = new State {
      whenIsActive {
        io.message_req.valid := True
        io.message_req.payload := queue
        when (io.message_req.fire) {
          goto(waitForInfo)
        }
      }
    }
    val waitForInfo = new State {
      whenIsActive {
        io.message_rsp.ready := True
        when (io.message_rsp.fire) {
          when (io.message_rsp.payload.valid) {
            goto(writeInfo1)
          } otherwise {
            goto(idle)
          }
        }
      }
    }
    val writeInfo1 = new State {
      onEntry {
        awDone := False
        wDone := False
      }
      whenIsActive {
        io.dma_bus.aw.payload.addr := dmaAddrs(queue)
        io.dma_bus.aw.payload.setUnprivileged
        io.dma_bus.aw.valid := !awDone
        assert(pcieS.messageSlotBits.value <= 8)
        assert(pcieS.readBufferCount < 256)
        assert(pcieS.readBufferLength <= 65535)
        io.dma_bus.w.payload.data := info.readLen.asBits.resize(16 bits) ## Mux(info.hasReadSlot, info.readSlot.resize(8 bits), U"8'xFF") ## info.messageSlot.resize(8 bits)
        io.dma_bus.w.setStrb
        io.dma_bus.w.valid := !wDone
        when ((awDone || io.dma_bus.aw.fire) && (wDone || io.dma_bus.w.fire)) {
          goto(writeInfo2)
        }
      }
    }
    val writeInfo2 = new State {
      onEntry {
        awDone := False
        wDone := False
      }
      whenIsActive {
        io.dma_bus.aw.payload.addr := dmaAddrs(queue) + 4
        io.dma_bus.aw.payload.setUnprivileged
        io.dma_bus.aw.valid := !awDone
        io.dma_bus.w.payload.data := info.writeLen.asBits
        io.dma_bus.w.setStrb
        io.dma_bus.w.valid := !wDone
        when ((awDone || io.dma_bus.aw.fire) && (wDone || io.dma_bus.w.fire)) {
          goto(writeInfo3)
        }
      }
    }
    val writeInfo3 = new State {
      onEntry {
        awDone := False
        wDone := False
      }
      whenIsActive {
        io.dma_bus.aw.payload.addr := dmaAddrs(queue) + 8
        io.dma_bus.aw.payload.setUnprivileged
        io.dma_bus.aw.valid := !awDone
        assert(pcieS.descriptorBits.value <= 8)
        io.dma_bus.w.payload.data := info.id ## U"8'x00" ## info.numDesc(7 downto 0)
        io.dma_bus.w.setStrb
        io.dma_bus.w.valid := !wDone
        when ((awDone || io.dma_bus.aw.fire) && (wDone || io.dma_bus.w.fire)) {
          goto(startTransfer)
        }
      }
    }
    val startTransfer = new State {
      whenIsActive {
        io.read_req.payload.slot := info.readSlot
        io.read_req.payload.pos := U(0)
        // Round up to 16B (fragment length), divide by 16, then subtract 1 because end is inclusive
        io.read_req.payload.end := (info.readLen - U(1))(pcieS.readBufferBits.value-1 downto 4)
        io.read_req.valid := True
        when (io.read_req.fire) {
          goto(transfer)
        }
      }
    }
    val transfer = new State {
      val transferAddr = Reg(UInt(32 bits))
      val dw = Reg(UInt(2 bits))
      onEntry {
        awDone := False
        wDone := False
        transferAddr := dmaAddrs(queue) + 12
        dw := 0
      }
      whenIsActive {
        io.dma_bus.aw.payload.addr := transferAddr
        io.dma_bus.aw.payload.setUnprivileged
        io.dma_bus.aw.valid := !awDone
        io.dma_bus.w.payload.data := io.read_rsp.payload.fragment.subdivideIn(32 bits)(dw)
        io.dma_bus.w.setStrb
        io.dma_bus.w.valid := !wDone && io.read_rsp.valid
        when ((awDone || io.dma_bus.aw.fire) && (wDone || io.dma_bus.w.fire)) {
          // Prepare next transfer
          dw := dw + 1
          transferAddr := transferAddr + 4
          awDone := False
          wDone := False

          when (dw === 3) {
            // Pop fragment
            io.read_rsp.ready := True
            when (io.read_rsp.last) {
              // Wait for writes to be completed
              goto(waitForWrites)
            }
          }
        }
      }
    }
    val waitForWrites = new State {
      whenIsActive {
        when (pendingWriteCompletions.value === 0) {
          // We're done with this message
          waitingForSoC(queue) := True
          goto(idle)
        }
      }
    }
  }

  val readAddr = Reg(UInt(32 bits))
  val readAddrsPending = Reg(UInt(30 bits))
  io.dma_bus.ar.valid := readAddrsPending =/= 0
  io.dma_bus.ar.payload.addr := readAddr
  io.dma_bus.ar.payload.setUnprivileged
  when (io.dma_bus.ar.fire) {
    readAddr := readAddr + 4
    readAddrsPending := readAddrsPending - 1
  }

  // 128 byte buffer for now, TODO: Raise to MPS
  val writeMem = Mem(Bits(128 bits), 8)

  val pull: StateMachine = new StateMachine {
    val queue = Reg(UInt(pcieS.queueBits))
    val info = Reg(MessageInfo(pcieS))
    val function = Reg(UInt(8 bits))

    val writePos = Reg(UInt(32 bits))
    val pendingWrite = Reg(UInt(32 bits))

    val idle: State = new State with EntryPoint {
      whenIsActive {
        when (waitingForComplete.orR) {
          val selected = OHToUInt(OHMasking.first(waitingForComplete))
          queue := selected
          readAddr := dmaAddrs(selected)
          readAddrsPending := 3
          goto(readInfo1)
        }
      }
    }
    val readInfo1 = new State {
      whenIsActive {
        io.dma_bus.r.ready := True
        when (io.dma_bus.r.fire) {
          info.messageSlot := io.dma_bus.r.payload.data(7 downto 0).asUInt.resized
          val readSlot = io.dma_bus.r.payload.data(15 downto 8).asUInt
          info.hasReadSlot := readSlot =/= U"8'xFF"
          info.readSlot := readSlot.resized
          info.readLen := io.dma_bus.r.payload.data(31 downto 16).asUInt.resized
          goto(readInfo2)
        }
      }
    }
    val readInfo2 = new State {
      whenIsActive {
        io.dma_bus.r.ready := True
        when (io.dma_bus.r.fire) {
          info.writeLen := io.dma_bus.r.payload.data.asUInt.resized
          goto(readInfo3)
        }
      }
    }
    val readInfo3 = new State {
      whenIsActive {
        io.dma_bus.r.ready := True
        when (io.dma_bus.r.fire) {
          info.numDesc := io.dma_bus.r.payload.data(7 downto 0).asUInt.resized
          function := io.dma_bus.r.payload.data(15 downto 8).asUInt.resized
          info.id := io.dma_bus.r.payload.data(31 downto 16).asUInt

          val dwLength = (info.writeLen + 3)(31 downto 2)
          readAddrsPending := dwLength
          writePos := 0
          pendingWrite := info.writeLen

          goto(fetch)
        }
      }
    }
    val isLastChunk = (pendingWrite <= 128)
    val fetch: State = new State {
      val dw = Reg(UInt(2 bits))
      val fragment = Reg(UInt(3 bits))

      val fetchLength = Mux(isLastChunk, pendingWrite(7 downto 0), U(128))
      val lastFetchAddr = fetchLength - 1
      val lastFragment = lastFetchAddr(6 downto 4)
      val lastDw = lastFetchAddr(3 downto 2)
      onEntry {
        dw := 0
        fragment := 0
      }
      whenIsActive {
        io.dma_bus.r.ready := True
        when (io.dma_bus.r.fire) {
          writeMem.write(fragment, io.dma_bus.r.payload.data #* 4, ConditionalContext.isTrue, UIntToOh(dw))
          dw := dw + 1
          when (dw === 3) (fragment := fragment + 1)

          when (dw === lastDw && fragment === lastFragment) {
            // If we just wrote to the first fragment, wait a cycle to give the read time to go through
            when (fragment === 0) {
              goto(pause)
            } otherwise {
              goto(write)
            }
          }
        }
      }
    }
    val pause = new State {
      whenIsActive {
        goto(write)
      }
    }
    val write = new State {
      val chunkReg = Reg(UInt(3 bits))
      val chunk = CombInit(chunkReg)
      chunkReg := chunk

      val chunkData = writeMem.readSync(chunk)
      onEntry {
        chunk := 0
      }
      whenIsActive {
        io.write_cmd.payload.fragment.queue := queue
        io.write_cmd.payload.fragment.func := function
        io.write_cmd.payload.fragment.slot := info.messageSlot
        io.write_cmd.payload.fragment.pos := writePos
        when (isLastChunk) {
          io.write_cmd.payload.fragment.length := pendingWrite
          io.write_cmd.payload.last := chunkReg === (pendingWrite - 1)(6 downto 4)
        } otherwise {
          io.write_cmd.payload.fragment.length := U(128)
          io.write_cmd.payload.last := chunkReg === 7
        }
        io.write_cmd.payload.fragment.data := chunkData
        io.write_cmd.valid := True

        when (io.write_cmd.fire) {
          chunk := chunkReg + 1
        }

        when (io.write_cmd.lastFire) {
          writePos := writePos + 128
          pendingWrite := pendingWrite - 128

          when (isLastChunk) {
            goto(complete)
          } otherwise {
            goto(fetch)
          }
        }
      }
    }
    val complete = new State {
      whenIsActive {
        io.complete_cmd.payload := info.toCompletion(queue, info.writeLen)
        io.complete_cmd.valid := True
        when (io.complete_cmd.fire) {
          waitingForComplete(queue) := False
          goto (idle)
        }
      }
    }
  }

  val pushstate = Bits(8 bits)
  push.postBuild { pushstate := push.stateReg.asBits.resized }
  bus.read(address = 1024, that = pushstate)
  bus.read(address = 1028, that = waitingForSoC)
  bus.read(address = 1032, that = waitingForComplete)
  bus.read(address = 1036, that = queueEnabled)
  bus.read(address = 1040, that = io.queue_ready)
  bus.read(address = 1044, that = push.queue)
}
