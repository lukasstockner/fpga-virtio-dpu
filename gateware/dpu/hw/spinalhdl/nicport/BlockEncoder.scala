package spinalhdl.nicport
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
 
case class BlockEncoder() extends Component {
  val io = new Bundle {
    val input = slave Stream(Fragment(PacketData()))
    val output = master Stream(Vec.fill(4)(Block()))
  }

  io.input.ready := False
  io.output.valid := True // Requirement
  io.output.payload := Vec.fill(4)(Block().idle())

  // TODO: Assert input good
  val blockData = io.input.payload.fragment.data.subdivideIn(64 bits)
  val blocks = Vec(blockData.map(Block().data(_)))

  val fsm = new StateMachine {
    val idle: State = new State with EntryPoint {
      whenIsActive {
        io.input.ready := io.output.ready
        when (io.input.valid) {
          io.output.payload(0) := Block().start(List(0x55, 0x55, 0x55, 0x55, 0x55, 0x55, 0xd5))
          io.output.payload(1) := blocks(1)
          io.output.payload(2) := blocks(2)
          io.output.payload(3) := blocks(3)
          when (io.output.fire) {
            goto(data)
          }
        }
      }
    }
    val data = new State {
      whenIsActive {
        io.input.ready := io.output.ready
        // TODO: Check good flag, spoil packet otherwise (by inserting an error block).
        // TODO: Assert input valid, or better, spoil packet.
        when (io.input.payload.last) {
          // If the last fragment is completely full, we need to add another fragment with a 0-byte termination.
          when (io.input.payload.length(4 downto 0) === U(0)) {
            io.output.payload := blocks
            when (io.output.fire) {
              goto(termination)
            }
          } elsewhen (io.input.payload.length(4 downto 0) >= U(24)) {
            io.output.payload(0) := blocks(0)
            io.output.payload(1) := blocks(1)
            io.output.payload(2) := blocks(2)
            io.output.payload(3) := Block().end(blockData(3), io.input.payload.length(2 downto 0))
            when (io.output.fire) {
              goto(idle)
            }
          } elsewhen (io.input.payload.length(4 downto 0) >= U(16)) {
            io.output.payload(0) := blocks(0)
            io.output.payload(1) := blocks(1)
            io.output.payload(2) := Block().end(blockData(2), io.input.payload.length(2 downto 0))
            io.output.payload(3) := Block().idle()
            when (io.output.fire) {
              goto(idle)
            }
          } elsewhen (io.input.payload.length(4 downto 0) >= U(8)) {
            io.output.payload(0) := blocks(0)
            io.output.payload(1) := Block().end(blockData(1), io.input.payload.length(2 downto 0))
            io.output.payload(2) := Block().idle()
            io.output.payload(3) := Block().idle()
            when (io.output.fire) {
              goto(idle)
            }
          } otherwise {
            io.output.payload(0) := Block().end(blockData(0), io.input.payload.length(2 downto 0))
            io.output.payload(1) := Block().idle()
            io.output.payload(2) := Block().idle()
            io.output.payload(3) := Block().idle()
            when (io.output.fire) {
              goto(idle)
            }
          }
        } otherwise {
          io.output.payload := blocks
        }
      }
    }
    val termination = new State {
      whenIsActive {
        io.output.payload := Vec(Block().end(List()), Block().idle(), Block().idle(), Block().idle())
        when (io.output.fire) {
          goto(idle)
        }
      }
    }
  }
}
