package spinalhdl.pcie

import spinal.core._

case class Settings(
    numQueues: Int,
    numFunctions: Int,
    readBufferLength: Int,
    messageSlotCount: Int,
    descriptorsPerMessage: Int,
    queueSize: Int,
    msiXVectors: Int, // per-function
    readBufferCount: Int,
    numConcurrentReads: Int,
    numConcurrentReadRequests: Int,
    opromPath: String,
) {
    assert(numQueues <= 0x10000)
    assert(numFunctions <= 0xff)
    assert(isPow2(readBufferLength))
    assert(readBufferLength >= 16) // 128b
    assert(isPow2(messageSlotCount))
    assert(isPow2(descriptorsPerMessage))
    assert(queueSize <= 0xffff)
    assert(msiXVectors <= 32)
    assert(isPow2(msiXVectors))
    val queueBits = BigInt(numQueues-1).bitCount bits
    val funcBits = BigInt(numFunctions-1).bitCount bits
    val readBufferBits = BigInt(readBufferLength-1).bitCount bits
    val readBufferBlocks = readBufferLength / 16 // 128b
    val readBufferBlockBits = BigInt(readBufferBlocks-1).bitCount bits
    val messageSlotBits = BigInt(messageSlotCount-1).bitCount bits
    val descriptorBits = BigInt(descriptorsPerMessage-1).bitCount bits
    val msiXVectorBits = BigInt(msiXVectors-1).bitCount bits
    val readSlotBits = BigInt(readBufferCount-1).bitCount bits
    val concurrentReadBits = BigInt(numConcurrentReads-1).bitCount bits
    val concurrentReadRequestBits = BigInt(numConcurrentReadRequests-1).bitCount bits
}
