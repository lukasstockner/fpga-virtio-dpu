package spinalhdl.nicport

import spinalhdl._
import spinalhdl.ip._

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._

case class AutonegPage() extends Bundle {
  val selector = Bits(5 bits)
  val nonce_echoed = Bits(5 bits)
  val pause_capability = Bits(2 bits)
  val reserved = Bool()
  val rf = Bool()
  val ack = Bool()
  val np = Bool()
  val nonce_transmitted = Bits(5 bits)
  val ability = Bits(23 bits)
  val fec_25g = Bits(2 bits)
  val fec_10g = Bits(2 bits)
}

case class AutonegRXStatus() extends Bundle {
  val block_lock = Bool()
  val page_lock = Bool()
  val page = AutonegPage()
}

case class AutonegRX() extends Component {
  val io = new Bundle {
    val raw = slave Flow(Block())
    val do_slip = out port Bool()

    val status = out port AutonegRXStatus()
  }

  val doSlip = Reg(Bool) init False
  io.do_slip := doSlip

  // The lane wrapper reverses the ordering, so the input here is LSB-first.
  val data = io.raw.payload.data ## io.raw.payload.header

  // Identify bit transitions
  val prevLast = RegNextWhen(data(65), io.raw.valid)
  val transition = data ^ (data(64 downto 0) ## prevLast)

  // CL73 autoneg uses differential manchester encoding, with one bit of actual data
  // per 66B block.
  // DME flips polarity at least once every block period, and potentially a second time in the middle
  // (that encodes the 0/1 data).
  // The exception to this is the violation delimiter at the start of the autoneg page.
  //
  // Therefore, we can achieve block lock by slipping the gearbox until there almost always
  // is a transition at the start of the block, then achieve alignment lock by skipping blocks
  // until the two blocks without any transition are almost always at the start of a 53-block period,
  // and then extract the data by comparing the signal at 25% and 75% of the block.
  val blockLock = new StateMachine {
    always {
      when (!io.raw.valid) {
        forceGoto(init)
      }
    }

    // Ideally, 51 out of every 53 blocks should have a transition at the same position.
    // In practice, we may have some bit errors, and the spec allows 0.2s skew, which is
    // ~2 bit positions.
    // Therefore, our criterion is to have a transition at bits 2-8 in at least 49 out of
    // the last 53 blocks.
    // While locked on, we're a bit more lenient and count transitions in 0-10 to accomodate
    // some level of drift.
    // Additionally, we check that there are no unexpected transitions (exactly one clock
    // transition, zero or one data transitions, and none in between).
    val invalidTransitions = Reg(UInt(3 bits))
    val countedBlocks = Reg(UInt(6 bits))
    val locked = Reg(Bool())

    val init = new State with EntryPoint {
      whenIsActive {
        locked := False
        goto(start)
      }
    }
    val start: State = new State {
      whenIsActive {
        invalidTransitions := U(0)
        countedBlocks := U(0)
        goto(count)
      }
    }
    val count = new State {
      whenIsActive {
        val numClockTransitions = Mux(locked, CountOne(transition(10 downto 0)), CountOne(transition(8 downto 2)))
        val numDataTransitions = Mux(locked, CountOne(transition(43 downto 33)), CountOne(transition(42 downto 35)))
        val hasInterimTransition = transition(32 downto 11).orR || transition(65 downto 44).orR
        val invalid = numClockTransitions =/= U(1) || numDataTransitions > U(1) || hasInterimTransition
        when (invalid && invalidTransitions === U(4)) {
          // This is the fifth invalid block, given up and slip.
          goto(slip)
        } elsewhen (countedBlocks === U(52)) {
          // We got to the end without hitting the threshold, so we appear to be locked.
          locked := True
          goto(start)
        } elsewhen (invalid) {
          invalidTransitions := invalidTransitions + 1
        }
        countedBlocks := countedBlocks + 1
      }
    }
    val slip = new StateDelay(2) {
      // We are making the transceiver slip by one bit.
      // To do so, we assert do_slip for one cycle
      // and then wait 2 cycles to stabilize (unsure if needed).
      onEntry {
        locked := False
        doSlip := True
      }
      whenIsActive {
        doSlip := False
      }
      whenCompleted {
        goto(init)
      }
    }
  }

  val pageLock = new Area {
    val block = Counter(53)
    val pagesSinceDeviation = Reg(UInt(3 bits)) init U(0)
    val locked = RegNextWhen(pagesSinceDeviation === U"3'd7", block.willOverflow)
    val slip = Bool()
    slip := False

    // Ideally, within each 53-block page, all pages but the second and fourth should have a clock transition.
    // In practice, we may have some bit errors. Therefore, our criterion is to have that pattern
    // in at least 7 of the last 8 pages.
    when (!blockLock.locked) {
      block.clear()
      pagesSinceDeviation := U(0)
    } otherwise {
      val hasTransition = transition(10 downto 0).orR
      val expectTransition = !(block.value === U(1) || block.value === U(3))
      when (hasTransition =/= expectTransition) {
        when (pagesSinceDeviation =/= U"3'd7") {
          // Two deviations in short succession -> give up and slip.
          slip := True
          // Reset previous deviation
          pagesSinceDeviation := U(7)
        } otherwise {
          pagesSinceDeviation := U(0)
        }
      } elsewhen (block.willOverflow) {
        // We made it through a page.
        pagesSinceDeviation := pagesSinceDeviation +| 1
      }
    }

    when (!slip) {
      block.increment()
    }
  }

  val page = Reg(Bits(48 bits))
  when (pageLock.block.value >= U(4) && pageLock.block.value =/= U(52)) {
    val blockBit = data(54) =/= data(21)
    // Shift in data LSB-first.
    page := blockBit ## page(47 downto 1)
  }

  val lastValidPage = RegNextWhen(page, pageLock.locked && pageLock.block.value === U(52)) init B(0)

  io.status.block_lock := blockLock.locked
  io.status.page_lock := pageLock.locked
  io.status.page.assignFromBits(lastValidPage)
}

case class AutonegTX() extends Component {
  val io = new Bundle {
    val tx = out port Block()
  }

  val block = CounterFreeRun(53)

  // The PRBS7 generator
  val prbs = Reg(Bits(7 bits)) init B(1)
  when (block.value === U(0)) {
    prbs := prbs(5 downto 0) ## (prbs(6) ^ prbs(5))
  }

  // The page to be transmitted
  val page = Bits(49 bits)
  page(4 downto 0) := B"5'b00001" // Selector
  page(9 downto 5) := B"5'b00000" // Echoed Nonce
  page(12 downto 10) := B"3'b000" // Pause
  page(13) := False // RF
  page(14) := False // Ack
  page(15) := False // NP
  page(20 downto 16) := B"5'b10101" // Transmitted Nonce
  page(43 downto 21) := B"23'b00000000000000000011000" // Ability: 40GBASE-KR4/CR4
  page(47 downto 44) := B"4'b0000" // FEC
  page(48) := prbs(6) // Random bit

  // The polarity at the start of the block (after the clock transition)
  val polarity = Reg(Bool()) init False
  // Whether we flip polarity in the middle (the encoded data)
  val data = (page ## B"4'b0000")(block.value)

  // Transmit order is header, then data, both LSB-first.
  io.tx.header.setAllTo(polarity)
  io.tx.data(30 downto 0).setAllTo(polarity)
  io.tx.data(63 downto 31).setAllTo(polarity ^ data)

  when (block.value === U(0) || block.value === U(2)) {
    // We're in the middle of a DME violation delimiter. Keep polarity the same, even
    // though we also didn't have a data transition.
  } elsewhen (data) {
    // We had a transition in the middle of the block, so keep polarity the same
    // so that the receiver will see a clock transition.
  } otherwise {
    // We had no transition in the middle of the block, so flip polarity
    // so that the receiver will see a clock transition.
    polarity := !polarity
  }
}

case class AutonegDUT() extends Component {
  val io = new Bundle {
    val status = out port AutonegRXStatus()
  }

  val rx = AutonegRX()
  val tx = AutonegTX()

  val txData = tx.io.tx.data ## tx.io.tx.header
  val lastData = RegNext(txData)

  val slip = Reg(UInt(8 bits)) init U(20)

  rx.io.raw.payload.header := (txData ## lastData)(slip, 2 bits)
  rx.io.raw.payload.data := (txData ## lastData)(slip + 2, 64 bits)
  rx.io.raw.valid := True

  when (rx.io.do_slip) {
    when (slip === U(65)) {
      slip := U(0)
    } otherwise {
      slip := slip + 1
    }
  }

  io.status := rx.io.status
}

object AutonegTest extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim/autoneg",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(AutonegDUT())
}
