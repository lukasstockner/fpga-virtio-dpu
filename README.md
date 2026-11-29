# Introduction
This repo contains a work-in-progress framework for building DPU-style offload hardware on FPGA boards.

The whole thing is still very much a hobbyist project, so don't expect anything in terms of stability etc.

At the moment, the whole thing is built for and tested on one devboard (with XCKU5P, QSFP28, PCIe x4 and DDR4 RAM), but is deliberately designed to be as standalone/hardware-agnostic as reasonably possible, so porting to other hardware shouldn't be too bad.

At the moment, the main components are:
- A hardware implementation of Virtio
  - Full PCIe device, not just vDPA or similar
  - Handles initialization, setup, queue management and data DMA
  - Device-agnostic, can be used for any specific Virtio device
  - Supports multiple PCIe functions (incl. SR-IOV), each its own Virtio device
  - On one side, exposes interfaces for reading messages, reading/writing data and sending completions
  - On the other side, connects to a PCIe MAC (currently Xilinx PCIE4, but should be easily adjustable for others)
- A 10/25/40/100G Ethernet PHY/MAC
  - Handles packet framing and FCS, 64b/66b coding, lane multiplexing/alignment etc.
  - Supports Clause 73 autonegotiation
  - On one side, exposes 256b-wide interfaces for sending and receiving packets
  - On the other side, connects to FPGA transceivers (currently Xilinx GTY, but should be easily adjustable for others)
  - Does NOT rely on Xilinx' 100G CMAC
- A basic virtio-net device implementation
- A basic LiteX-based SoC (300MHz RISC-V, 1GbE, serial console) for control/management tasks

The actual DPU component is written in [SpinalHDL](https://spinalhdl.github.io/SpinalDoc-RTD/master/index.html), while the SoC and board-level design is based on [LiteX](https://github.com/enjoy-digital/litex) and the firmware is written in Rust.

# Structure
```
gateware/                 # Sources for building the FPGA bitstream
  dpu/                    # The actual DPU component
    hw/spinalhdl          # SpinalHDL sources
      pcie/               # Virtio core & PCIe
      nicport/            # Ethernet PHY/MAC
    hw/sim                # cocotb testbenches
  soc/                    # SoC components and board support
  xilinx/                 # Xilinx-specific IP definitions etc.
firmware/                 # Sources for the SoC firmware
  pac/                    # Auto-generated Peripheral Access Crate
  hal/                    # Hardware Abstraction Layer Crate
  src/                    # Main firmware sources
```

# Current state
- 40G link comes up (tested with ConnectX-3 using DAC and SR4 fiber)
- Multi-function virtio-net comes up and works on Linux host
- iperf3 gives 17 Gbit/s TX and 10 Gbit/s RX
  - Theoretical limit is ~30 Gbit/s due to PCIe Gen3 x4 link
  - Current bottlenecks are descriptor polling latency and CPU processing (due to current lack of checksum offload)
- Netboot via modified UEFI OVMF driver in option ROM works
- Embedded SoC runs firmware (fetched over its Ethernet port), can do e.g. eye diagrams or PCIe sniffing

## TODOs
- Clock speed DRP for 25/100G, and 4:10 gearbox for 100G
- Checksum offload for virtio-net
- Multiqueue/RSS support (currently supports multiple devices, but only 1 QP each)
- Descriptor polling optimizations
- More counters, status flags etc
- Hooking up virtio (for device emulation) and networking to the embedded SoC
- Adding packet processing examples

## Current limitations
- Virtio is not fully spec-compliant, notably:
  - No split queues, only packed
  - Hacky PCI config space workaround for FPGA limitation
  - Notification suppression is ignored
- Queue resets (either via config BAR or FLR) while traffic is in-flight can get stuck
- 25/100G needs RS-FEC support to be spec-compliant
  - At least encoding and error detection is not that hard, just needs to be done
- The FPGA design does not use tandem configuration, so it needs to be powered up before the host system

# Build requirements
- Python, with packages from gateware/soc/requirements.txt
- meson
- sbt
- jq
- RISC-V compiler
- FPGA toolchain (tested with Vivado 2025.2)
- Rust toolchain
- form (https://crates.io/crates/form)
- svd2rust (https://crates.io/crates/svd2rust)
