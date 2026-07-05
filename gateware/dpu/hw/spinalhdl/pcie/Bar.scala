package spinalhdl.pcie

import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class PcieTLPAttributes() extends Bundle {
  val noSnoop = Bool()
  val relaxedOrdering = Bool()
  val idBasedOrdering = Bool()
}

case class PcieCQDescriptor() extends Bundle {
  val addressType = Bits(2 bits)
  val addressDW = UInt(62 bits)
  val dwordCount = UInt(11 bits)
  val reqType = Bits(4 bits)
  val reserved1 = Bool()
  val requester = Bits(16 bits)
  val tag = Bits(8 bits)
  val function = UInt(8 bits)
  val bar = UInt(3 bits)
  val barAperture = UInt(6 bits)
  val tc = Bits(3 bits)
  val attrs = PcieTLPAttributes()
  val reserved2 = Bool()
}

case class PcieCCDescriptor() extends Bundle {
  val lowerAddr = UInt(7 bits)
  val reserved1 = Bool()
  val addressType = Bits(2 bits)
  val reserved2 = Bits(6 bits)
  val byteCount = UInt(13 bits)
  val lockedRead = Bool()
  val reserved3 = Bits(2 bits)
  val dwordCount = UInt(11 bits)
  val status = Bits(3 bits)
  val poisoned = Bool()
  val reserved4 = Bool()
  val requester = Bits(16 bits)
  val tag = Bits(8 bits)
  val completerFunc = UInt(8 bits)
  val completerBus = UInt(8 bits)
  val completerIdEnable = Bool()
  val tc = Bits(3 bits)
  val attrs = PcieTLPAttributes()
  val forceECRC = Bool()
}

// BIG TODO: FUNCTION AWARENESS
case class PcieBar() extends Component {
  val io = new Bundle {
    val req = slave Stream (Fragment(TLP(TLP_CQ_User())))
    val rsp = master Stream (Fragment(TLP(TLP_CC_User())))

    // One bit per function.
    // 0 means 64B, 1 means 128B.
    val rcb = in port Bits(4 bits)

    // Values mean 128B, 256B, 512B and 1024B respectively.
    val maxPayload = in port Bits(2 bits)

    val err = out port Reg(UInt(8 bits)) init U(0)
  }

  io.err := U(0)

  // We're running the PCIe block in dword-aligned mode.
  // Therefore, if we get e.g. a 16-byte write to 0x004, the 128-bit data bus
  // will hold data for the dwords at 0x004/0x008/0x00C/0x010.
  // However, if we get e.g. a 16-byte write to 0x010, the 128-bit data bus
  // will hold data for the dwords at 0x010/0x014/0x018/0x01C.
  // Therefore, we can't have a single memory with 128-bit width here, since
  // depending on the address alignment, we'd potentially need two masked writes.
  //
  // Instead, we implement a DW-level rotation internally.
  // This way, e.g. the (0x004, 0x008, 0x00C, 0x010) data bus will be turned into
  // (0x010, 0x004, 0x008, 0x00C), while e.g. (0x010, 0x014, 0x018, 0x01C) remains
  // as-is.
  // Byte-valid and target address are rotated accordingly.
  // Then, the result can go straight to mem.
  val memA = Mem(Bits(32 bits), 1024)
  val memB = Mem(Bits(32 bits), 1024)
  val memC = Mem(Bits(32 bits), 1024)
  val memD = Mem(Bits(32 bits), 1024)

  val requestDescriptor = Reg(PcieCQDescriptor())
  val requestUser = Reg(TLP_CQ_User())

  // We expose a 16KiB BAR, so 4K DWs, so we need 12 bits to store the address.
  // Initialized during descriptor read, then incremented while processing data.
  val targetAddrDW = Reg(UInt(12 bits))
  // DW count of the current request.
  // Initialized during descriptor read, then decremented while processing data.
  val countDW = Reg(UInt(11 bits))
  // Whether we're currently processing the first data beat (meaning, whether
  // firstBE applies)
  val firstBeat = Reg(Bool())
  // Remaining bytes to complete the read request.
  // Initialized in the init stage when receiving a read request.
  val remainingBytes = Reg(UInt(13 bits))
  // Whether we're currently sending the first completion.
  // Initialized in the init stage when receiving a read request.
  val firstCompletion = Reg(Bool())
  // End address of the current completion.
  // Either an RCB boundary, or the actual end of the reat.
  val completionEndDW = Reg(UInt(13 bits))

  // BE rules:
  // - first_be applies to first DW
  //   - may only be zero if req. is one DW
  // - last_be applies to last DW
  //   - must be zero if req. is one DW
  //   - must not be zero if req. is more than one DW
  // - "zero length request" is one DW with zeroed first_be
  //   - Read response must return 1DW
  val busBE = Bits(16 bits)
  // countDW==1 -> byte 0 is last DW and so on
  switch (countDW) {
    is (U(0)) {
      busBE := B"16'x0000"
    }
    is (U(1)) {
      busBE := B"12'x000" ## requestUser.last_be
    }
    is (U(2)) {
      busBE := B"8'x00" ## requestUser.last_be ## B"4'xF"
    }
    is (U(3)) {
      busBE := B"4'x0" ## requestUser.last_be ## B"8'xF"
    }
    is (U(4)) {
      busBE := requestUser.last_be ## B"12'xF"
    }
    default {
      busBE := B"16'xFFFF"
    }
  }
  // firstBE overrides others
  when (firstBeat) {
    busBE(3 downto 0) := requestUser.first_be
  }

  // 0: 128-bit data bus is fine as-is
  // 1: Need to rotate one DW (so ABCD into BCDA)
  // 2: Need to rotate two DW (so ABCD into CDAB)
  // 3: Need to rotate three DW (so ABCD into DABC)
  val alignment = targetAddrDW(1 downto 0)
  val alignedTargetAddr128b = targetAddrDW(11 downto 2)
  val alignedData = Bits(128 bits)
  val alignedBE = Bits(16 bits)
  val alignedUserBE = Bits(16 bits)  // TODO: Purely for testing
  switch (alignment) {
    is (U"2'b00") {
      alignedData := io.req.payload.fragment.data
      alignedBE := busBE
      alignedUserBE := io.req.payload.fragment.user.byte_en(15 downto 0)
    }
    is (U"2'b01") {
      alignedData := io.req.payload.fragment.data.rotateLeft(32)
      alignedBE := busBE.rotateLeft(4)
      alignedUserBE := io.req.payload.fragment.user.byte_en(15 downto 0).rotateLeft(4)
    }
    is (U"2'b10") {
      alignedData := io.req.payload.fragment.data.rotateLeft(64)
      alignedBE := busBE.rotateLeft(8)
      alignedUserBE := io.req.payload.fragment.user.byte_en(15 downto 0).rotateLeft(8)
    }
    is (U"2'b11") {
      alignedData := io.req.payload.fragment.data.rotateLeft(96)
      alignedBE := busBE.rotateLeft(12)
      alignedUserBE := io.req.payload.fragment.user.byte_en(15 downto 0).rotateLeft(12)
    }
  }

  io.req.ready := False
  io.rsp.valid := False
  io.rsp.payload.last := False
  io.rsp.payload.fragment.data := B(0)
  io.rsp.payload.fragment.keep_dw := B(0)
  io.rsp.payload.fragment.user.discontinue := False
  io.rsp.payload.fragment.user.parity := B(0)

  val fsm = new StateMachine {
    val idle: State = new State with EntryPoint {
      whenIsActive {
        io.req.ready := True
        when(io.req.fire) {
          // DEBUG: Make sure this is actually the start of a packet
          when(!io.req.payload.fragment.user.sop) {
            io.err := U(2)
            goto(discardPacket)
          }
          when(!io.req.isFirst) {
            io.err := U(3)
            goto(discardPacket)
          }

          val desc = PcieCQDescriptor()
          desc.assignFromBits(io.req.payload.fragment.data)
          requestDescriptor := desc
          requestUser := io.req.payload.fragment.user

          switch (desc.reqType) {
            is (B"4'b0000") {
              // Read, must be descriptor-only
              when (!io.req.payload.last) {
                io.err := U(4)
                goto(discardPacket)
              } otherwise {
                targetAddrDW := desc.addressDW.resize(12 bits)
                countDW := desc.dwordCount
                firstCompletion := True

                // Calculate remainingBytes
                val firstBE = io.req.payload.fragment.user.first_be
                val lastBE = io.req.payload.fragment.user.last_be
                when (lastBE === B"4'x0") {
                  // Single-DW request
                  switch (firstBE) {
                    is (B"4'b0000", B"4'b0001", B"4'b0010", B"4'b0100", B"4'b1000") {
                      remainingBytes := U(1)
                    }
                    is (B"4'b1100", B"4'b0110", B"4'b0011") {
                      remainingBytes := U(2)
                    }
                    is (B"4'b1010", B"4'b1110", B"4'b0101", B"4'b0111") {
                      remainingBytes := U(3)
                    }
                    is (B"4'b1001", B"4'b1011", B"4'b1101", B"4'b1111") {
                      remainingBytes := U(4)
                    }
                  }
                } otherwise {
                  // Multi-DW request
                  val missingInFirst = UInt(2 bits)
                  when (firstBE(0)) {
                    missingInFirst := U(0)
                  } elsewhen (firstBE(1)) {
                    missingInFirst := U(1)
                  } elsewhen (firstBE(2)) {
                    missingInFirst := U(2)
                  } otherwise {
                    missingInFirst := U(3)
                  }
                  val missingInLast = UInt(2 bits)
                  when (lastBE(3)) {
                    missingInLast := U(0)
                  } elsewhen (lastBE(2)) {
                    missingInLast := U(1)
                  } elsewhen (lastBE(1)) {
                    missingInLast := U(2)
                  } otherwise {
                    missingInLast := U(3)
                  }
                  remainingBytes := (desc.dwordCount << 2) - missingInFirst - missingInLast
                }

                goto(sendReadDescriptor)
              }
            }
            is (B"4'b0001") {
              targetAddrDW := desc.addressDW.resize(12 bits)
              countDW := desc.dwordCount
              firstBeat := True
              goto(handleWrite)
            }
            is (B"4'b1100", B"4'b1101", B"4'b1110") {
              // Unhandled (posted) message
              io.err := U(5)
              goto(discardPacket)
            }
            is (B"4'b1111") {
              // Reserved
              io.err := U(9)
              goto(discardPacket)
            }
            default {
              // Unhandled non-posted request type (e.g. IO, atomic, locked, config)
              io.err := U(6)
              goto(sendUnsupportedRequest)
            }
          }
        }
      }
    }
    val sendReadDescriptor: State = new State {
      whenIsActive {
        val desc = PcieCCDescriptor()
        desc.reserved1 := False
        desc.reserved2 := B(0)
        desc.reserved3 := B(0)
        desc.reserved4 := False
        desc.addressType := B"2'b00"
        desc.lockedRead := False
        desc.status := B"3'b000"
        desc.poisoned := False
        desc.completerFunc := U(0) //TODO
        desc.completerBus := U(0)
        desc.completerIdEnable := False
        desc.forceECRC := False

        desc.requester := requestDescriptor.requester
        desc.tag := requestDescriptor.tag
        desc.tc := requestDescriptor.tc
        desc.attrs := requestDescriptor.attrs

        /* Notes:
           - Zero-length reads (1DW, firstBE zero) must respond with 1DW of undefined data
           - First completion must start at read address
           - Last completion must end at read address + length
           - Intermediate boundaries must be aligned to RCB
           - Reads may never cross 4KB boundary
           - dwordCount is DWs in CURRENT completion!
           - byteCount is remaining bytes to complete the read, INCLUDING this completion
             -> single-completion read just has full byte count in here
             -> subsequent completions have full byte count minus prev. completions
           - US+ doesn't allow stalling mid-transmission
         */

        when (firstCompletion) {
          when (requestUser.first_be(0)) {
            desc.lowerAddr(1 downto 0) := U"2'b00"
          } elsewhen (requestUser.first_be(1)) {
            desc.lowerAddr(1 downto 0) := U"2'b01"
          } elsewhen (requestUser.first_be(2)) {
            desc.lowerAddr(1 downto 0) := U"2'b10"
          } elsewhen (requestUser.first_be(3)) {
            desc.lowerAddr(1 downto 0) := U"2'b11"
          } otherwise {
            desc.lowerAddr(1 downto 0) := U"2'b00"
          }
          desc.lowerAddr(6 downto 2) := targetAddrDW(4 downto 0)
        } otherwise {
          desc.lowerAddr := U(0)
        }
        desc.byteCount := remainingBytes

        // Boundary logic:
        // - targetAddrDW holds the current start position
        // - countDW holds how many DWs we will still send
        // -> targetAddrDW + countDW is the end address
        // - Each completion must end at an RCB or the end address
        // - Size of each completion is limited by max payload size
        // -> compute largest permitted end address: (targetAddrDW + maxPayloadDW) & rcbMask
        // -> compute actual end address: min(largestPermittedEnd, totalEnd)
        // -> compute DW count in current completion
        val endAddrDW = targetAddrDW +^ countDW
        val maxCountDW = UInt(11 bits)
        switch (io.maxPayload) {
          is (B"2'b00") {
            maxCountDW := U(32)
          }
          is (B"2'b01") {
            maxCountDW := U(64)
          }
          is (B"2'b10") {
            maxCountDW := U(128)
          }
          is (B"2'b11") {
            maxCountDW := U(256)
          }
        }
        val rcbMask = B"8'b11111111" ## io.rcb(0) ## B"4'b0000"
        val maxEndDW = (targetAddrDW +^ maxCountDW) & rcbMask.asUInt
        val endDW = Mux(maxEndDW > endAddrDW, endAddrDW, maxEndDW)
        completionEndDW := endDW
        desc.dwordCount := (endDW - targetAddrDW).resize(11 bits)

        // Read first DW
        val firstDataDW = Bits(32 bits)
        switch (alignment) {
          is (U"2'b00") {
            firstDataDW := memA.readSync(alignedTargetAddr128b)
          }
          is (U"2'b01") {
            firstDataDW := memB.readSync(alignedTargetAddr128b)
          }
          is (U"2'b10") {
            firstDataDW := memC.readSync(alignedTargetAddr128b)
          }
          is (U"2'b11") {
            firstDataDW := memD.readSync(alignedTargetAddr128b)
          }
        }

        val singleDW = countDW === U(1)

        io.rsp.valid := True
        io.rsp.payload.last := singleDW
        io.rsp.payload.fragment.data := firstDataDW ## desc.asBits
        io.rsp.payload.fragment.keep_dw := B"4'xF"

        when (io.rsp.fire) {
          // Mark one DW as sent
          countDW := countDW - 1
          targetAddrDW := targetAddrDW + 1
          // First completion is underway, future ones will be subsequent ones
          firstCompletion := False
          when (singleDW) {
            goto(idle)
          } otherwise {
            goto(sendReadData)
          }
        }
      }
    }
    val sendReadData = new State {
      whenIsActive {
        // How many DWs are left in this completion?
        // - 0: Invalid (should have gone back to sendReadDescriptor)
        // - 1-4: Send that many DWs, then go back to sendReadDescriptor
        // - More than 4: Send four DWs, then go for another round
        val leftDW = completionEndDW -| targetAddrDW
        when (leftDW === U(0)) {
          io.err := U(10)
        }
        val nextTargetAddrDW = targetAddrDW + 4
        val isLast = leftDW <= U(4)
        io.rsp.valid := True
        io.rsp.payload.last := isLast
        io.rsp.payload.fragment.keep_dw(0) := True
        io.rsp.payload.fragment.keep_dw(1) := leftDW > U(1)
        io.rsp.payload.fragment.keep_dw(2) := leftDW > U(2)
        io.rsp.payload.fragment.keep_dw(3) := leftDW > U(3)

        val data128b = memD.readSync(alignedTargetAddr128b) ## memC.readSync(alignedTargetAddr128b) ## memB.readSync(alignedTargetAddr128b) ## memA.readSync(alignedTargetAddr128b)
        switch (alignment) {
          is (U"2'b00") {
            io.rsp.payload.fragment.data := data128b
          }
          is (U"2'b01") {
            io.rsp.payload.fragment.data := data128b.rotateRight(32)
          }
          is (U"2'b10") {
            io.rsp.payload.fragment.data := data128b.rotateRight(64)
          }
          is (U"2'b11") {
            io.rsp.payload.fragment.data := data128b.rotateRight(96)
          }
        }

        when (io.rsp.fire) {
          // Advance progress
          countDW := countDW -| 4
          targetAddrDW := targetAddrDW + 4

          when (isLast && countDW === U(0)) {
            // We're done sending all data
            goto(idle)
          } elsewhen (isLast) {
            // We're done with this completion, but need another one
            goto(sendReadDescriptor)
          }
        }
      }
    }
    val handleWrite = new State {
      whenIsActive {
        io.req.ready := True
        when(io.req.fire) {
          // Write data
          memA.write(alignedTargetAddr128b, alignedData(31 downto 0), mask = alignedBE(3 downto 0))
          memB.write(alignedTargetAddr128b, alignedData(63 downto 32), mask = alignedBE(7 downto 4))
          memC.write(alignedTargetAddr128b, alignedData(95 downto 64), mask = alignedBE(11 downto 8))
          memD.write(alignedTargetAddr128b, alignedData(127 downto 96), mask = alignedBE(15 downto 12))
          // Advance progress
          countDW := countDW -| 4
          targetAddrDW := targetAddrDW + 4
          firstBeat := False
          // Go back to idle when done, no need to reply
          when (io.req.payload.last) {
            goto(idle)
          }
          // Test
          when (alignedUserBE =/= alignedBE) {
            io.err := U(8)
          }
          // TODO: Handle discontinue
        }
      }
    }
    val sendUnsupportedRequest = new State {
      // We received an unsupported non-posted request, so generate a completion
      // with Unsupported Request status.
      whenIsActive {
        val desc = PcieCCDescriptor()
        desc.reserved1 := False
        desc.reserved2 := B(0)
        desc.reserved3 := B(0)
        desc.reserved4 := False
        desc.addressType := B"2'b00"
        desc.lockedRead := False
        desc.status := B"3'b001" // Unsupported Request
        desc.poisoned := False
        desc.completerFunc := U(0) //TODO
        desc.completerBus := U(0)
        desc.completerIdEnable := False
        desc.forceECRC := False

        desc.lowerAddr := U(0)
        desc.byteCount := U(0)
        desc.dwordCount := U(0)
        desc.requester := requestDescriptor.requester
        desc.tag := requestDescriptor.tag
        desc.tc := requestDescriptor.tc
        desc.attrs := requestDescriptor.attrs

        val upperDW = B"8'x00" ## requestUser.tph_st_tag ## B"5'x00" ## requestUser.tph_type ## requestUser.tph_present ## requestUser.last_be ## requestUser.first_be

        io.rsp.valid := True
        io.rsp.payload.last := False
        io.rsp.payload.fragment.data := upperDW ## desc.asBits
        io.rsp.payload.fragment.keep_dw := B"4'xF"

        when (io.rsp.fire) {
          goto(sendUnsupportedRequest2)
        }
      }
    }
    val sendUnsupportedRequest2 = new State {
      // Follow-up to unsupportedRequest, sends the original descriptor
      whenIsActive {
        io.rsp.valid := True
        io.rsp.payload.last := True
        io.rsp.payload.fragment.data := requestDescriptor.asBits
        io.rsp.payload.fragment.keep_dw := B"4'xF"

        when (io.rsp.fire) {
          goto(idle)
        }
      }
    }
    val discardPacket = new State {
      // We decided to not care about this packet,
      // so just discard the data until the packet is done.
      whenIsActive {
        io.req.ready := True
        when (io.req.fire && io.req.payload.last) {
          goto(idle)
        }
      }
    }
  }
}
