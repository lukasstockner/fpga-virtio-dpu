package spinalhdl.pcie

import spinal.core.SpinalConfig

object PcieDUT extends App {
  val config = SpinalConfig(
    targetDirectory = "hw/gen/sim/pcie",
    privateNamespace = true,
    genLineComments = true
  )

  config.generateVerilog(PcieSystem(false, false, false, false))
}
