package spinalhdl.nicport
import spinal.core._
import spinal.lib._

// LSB-first
case class CRC() extends Component {
  val io = new Bundle {
    val data = in port Bits(256 bits)
    val state = in port Bits(32 bits)
    val result = out port Bits(32 bits)
  }

  io.result(0) := (io.data & B"256'x04d101df481b4e5af182fa07eb46de2f17830a34c6f00657cee3d50174482112").xorR ^ (io.state & B"32'x74482112").xorR
  io.result(1) := (io.data & B"256'x09a203be90369cb5e305f40fd68dbc5e2f0614698de00caf9dc7aa02e8904225").xorR ^ (io.state & B"32'xe8904225").xorR
  io.result(2) := (io.data & B"256'x1344077d206d396bc60be81fad1b78bc5e0c28d31bc0195f3b8f5405d120844a").xorR ^ (io.state & B"32'xd120844a").xorR
  io.result(3) := (io.data & B"256'x26880efa40da72d78c17d03f5a36f178bc1851a6378032be771ea80ba2410895").xorR ^ (io.state & B"32'xa2410895").xorR
  io.result(4) := (io.data & B"256'x4d101df481b4e5af182fa07eb46de2f17830a34c6f00657cee3d50174482112a").xorR ^ (io.state & B"32'x4482112a").xorR
  io.result(5) := (io.data & B"256'x9a203be90369cb5e305f40fd68dbc5e2f0614698de00caf9dc7aa02e89042255").xorR ^ (io.state & B"32'x89042255").xorR
  io.result(6) := (io.data & B"256'x3091760d4ec8d8e6913c7bfd3af155eaf74187057af193a47616955c664065b8").xorR ^ (io.state & B"32'x664065b8").xorR
  io.result(7) := (io.data & B"256'x6122ec1a9d91b1cd2278f7fa75e2abd5ee830e0af5e32748ec2d2ab8cc80cb71").xorR ^ (io.state & B"32'xcc80cb71").xorR
  io.result(8) := (io.data & B"256'xc245d8353b23639a44f1eff4ebc557abdd061c15ebc64e91d85a5571990196e3").xorR ^ (io.state & B"32'x990196e3").xorR
  io.result(9) := (io.data & B"256'x805ab1b53e5d896e786125ee3ccc7178ad8f321f117c9b747e577fe2464b0cd4").xorR ^ (io.state & B"32'x464b0cd4").xorR
  io.result(10) := (io.data & B"256'x046462b534a05c860140b1db92de3cde4c9d6e0ae40930bf324d2ac5f8de38bb").xorR ^ (io.state & B"32'xf8de38bb").xorR
  io.result(11) := (io.data & B"256'x08c8c56a6940b90c028163b725bc79bc993adc15c812617e649a558bf1bc7176").xorR ^ (io.state & B"32'xf1bc7176").xorR
  io.result(12) := (io.data & B"256'x11918ad4d28172180502c76e4b78f3793275b82b9024c2fcc934ab17e378e2ec").xorR ^ (io.state & B"32'xe378e2ec").xorR
  io.result(13) := (io.data & B"256'x232315a9a502e4300a058edc96f1e6f264eb7057204985f99269562fc6f1c5d8").xorR ^ (io.state & B"32'xc6f1c5d8").xorR
  io.result(14) := (io.data & B"256'x46462b534a05c860140b1db92de3cde4c9d6e0ae40930bf324d2ac5f8de38bb0").xorR ^ (io.state & B"32'x8de38bb0").xorR
  io.result(15) := (io.data & B"256'x8c8c56a6940b90c028163b725bc79bc993adc15c812617e649a558bf1bc71760").xorR ^ (io.state & B"32'x1bc71760").xorR
  io.result(16) := (io.data & B"256'x1dc9ac92600c6fdaa1ae8ce35cc9e9bc30d8888dc4bc299b5da9647f43c60fd2").xorR ^ (io.state & B"32'x43c60fd2").xorR
  io.result(17) := (io.data & B"256'x3b935924c018dfb5435d19c6b993d37861b1111b89785336bb52c8fe878c1fa5").xorR ^ (io.state & B"32'x878c1fa5").xorR
  io.result(18) := (io.data & B"256'x7726b2498031bf6a86ba338d7327a6f0c362223712f0a66d76a591fd0f183f4a").xorR ^ (io.state & B"32'x0f183f4a").xorR
  io.result(19) := (io.data & B"256'xee4d649300637ed50d74671ae64f4de186c4446e25e14cdaed4b23fa1e307e95").xorR ^ (io.state & B"32'x1e307e95").xorR
  io.result(20) := (io.data & B"256'xd84bc8f948ddb3f0eb6a343227d845ec1a0b82e88d329fe2147592f54828dc39").xorR ^ (io.state & B"32'x4828dc39").xorR
  io.result(21) := (io.data & B"256'xb446902dd9a029bb27569263a4f655f723940fe5dc953993e608f0ebe4199960").xorR ^ (io.state & B"32'xe4199960").xorR
  io.result(22) := (io.data & B"256'x6c5c2184fb5b1d2cbf2fdec0a2aa75c150ab15ff7fda757002f234d6bc7b13d3").xorR ^ (io.state & B"32'xbc7b13d3").xorR
  io.result(23) := (io.data & B"256'xd8b84309f6b63a597e5fbd814554eb82a1562bfeffb4eae005e469ad78f627a7").xorR ^ (io.state & B"32'x78f627a7").xorR
  io.result(24) := (io.data & B"256'xb5a187cca5773ae80d3d810561ef092a552f5dc93999d397c52b065b85a46e5d").xorR ^ (io.state & B"32'x85a46e5d").xorR
  io.result(25) := (io.data & B"256'x6f920e4602f53b8aebf9f80d2898cc7bbdddb1a6b5c3a17844b5d9b67f00fda8").xorR ^ (io.state & B"32'x7f00fda8").xorR
  io.result(26) := (io.data & B"256'xdf241c8c05ea7715d7f3f01a513198f77bbb634d6b8742f0896bb36cfe01fb50").xorR ^ (io.state & B"32'xfe01fb50").xorR
  io.result(27) := (io.data & B"256'xba9938c743cfa0715e651a334925efc1e0f5ccae11fe83b6dc34b3d8884bd7b2").xorR ^ (io.state & B"32'x884bd7b2").xorR
  io.result(28) := (io.data & B"256'x71e37051cf840eb84d48ce61790d01acd6689368e50d013a768ab2b064df8e77").xorR ^ (io.state & B"32'x64df8e77").xorR
  io.result(29) := (io.data & B"256'xe3c6e0a39f081d709a919cc2f21a0359acd126d1ca1a0274ed156560c9bf1cef").xorR ^ (io.state & B"32'xc9bf1cef").xorR
  io.result(30) := (io.data & B"256'xc35cc098760b74bbc4a1c3820f72d89c4e21479752c402be14c91fc0e73618cd").xorR ^ (io.state & B"32'xe73618cd").xorR
  io.result(31) := (io.data & B"256'x826880efa40da72d78c17d03f5a36f178bc1851a6378032be771ea80ba241089").xorR ^ (io.state & B"32'xba241089").xorR
}

case class ReceiveFCS() extends Component {
  val io = new Bundle {
    val inPackets = slave Flow(Fragment(Bits(256 bits)))
    val padLength = in port UInt(5 bits)

    val outPackets = master Flow(Fragment(Bits(256 bits)))
    val outPadLength = out port Reg(UInt(5 bits))
    val outValid = out port Reg(Bool())
  }

  io.outValid := False
  
  val crcState = Reg(Bits(32 bits)) init B(0)
  val crc = CRC()
  crc.io.state := crcState

  // Set the CRC data input - mosty passthrough, we just need to mask
  // out the padding bytes.
  val nextFlip = Reg(Bits(24 bits)) init B(0)
  when (io.inPackets.first) {
    val mask = Bits(256 bits).setAll() |<< (io.padLength << 3)
    val firstFour = B"256'xffffffff" << (io.padLength << 3)
    crc.io.data := (io.inPackets.payload.fragment & mask) ^ firstFour(255 downto 0)
    nextFlip := firstFour(279 downto 256)
  } otherwise {
    crc.io.data := io.inPackets.payload.fragment ^ nextFlip.resized
    when (io.inPackets.fire) {
      nextFlip := B(0)
    }
  }

  // Handle the CRC state output.
  when (io.inPackets.valid) {
    when (io.inPackets.payload.last) {
      // Reset CRC state for next packet
      crcState := B(0)
    } otherwise {
      crcState := crc.io.result
    }
  }
  // Check if we got the expected value (correct FCS gives constant output)
  val crcValid = crc.io.result === B"32'xdebb20e3"
  val crcValidReg = RegNext(crcValid)

  // Set the output pad length.
  // Since we drop the FCS here, the output will have 4 more pad bytes.
  // If this overflows, we just have one fragment less.
  io.outPadLength := RegNextWhen(io.padLength, io.inPackets.isFirst) + U(4)

  // Realign the output to have the padding at the end.
  val output = Flow(Fragment(Bits(256 bits)))
  output.setIdle()

  // Rotate start of data to be at bit 0.
  val rotated = io.inPackets.payload.fragment.rotateRight(io.padLength << 3)
  // Remember the previous data
  val prevData = RegNextWhen(rotated, io.inPackets.fire)

  // We buffer data for one cycle, so we start outputting on the second fragment,
  // and we'll have one more (partial) fragment to go after the last input fragment.
  // Note that that might overlap with the next input packet's first fragment.
  // The only exception to this is when the last partial fragment would be 4 bytes
  // or less, because we trip the FCS from the output. In that case, the last output
  // fragment coincides with the last input fragment.
  val pendingFlush = Reg(Bool) init False
  when (pendingFlush) {
    output.payload.fragment := prevData
    output.payload.last := True
    output.valid := True
    io.outValid := crcValidReg
    pendingFlush := False
  } elsewhen (io.inPackets.isTail) {
    // Mask that selects valid bits in prevData
    val mask = Bits(256 bits).setAll() |>> (io.padLength << 3)
    output.payload.fragment := (rotated & ~mask) | (prevData & mask)
    when (io.inPackets.isLast) {
      when (io.padLength >= U(28)) {
        // Skip last fragment.
        output.payload.last := True
        io.outValid := crcValid
      } otherwise {
        output.payload.last := False
        pendingFlush := True
      }
    } otherwise {
      output.payload.last := False
    }
    output.valid := True
  }

  // Delay by one cycle so we'll have the check result ready
  // even if we drop the last fragment.
  output >-> io.outPackets
}

object ReceiveFCSVerilog extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(ReceiveFCS())
}
