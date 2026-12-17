#!/bin/bash
set -eEuxo pipefail

TARGET=$(pwd)

cd "$(dirname "$0")"

BOARD="$1"
BUILD="build/${BOARD}_platform"
rm -rf "${BUILD}"

# Build DPU
pushd dpu/
sbt "runMain spinalhdl.BuildTopLevel"
popd

# Build SoC
ARGS=(
    # Single-core RISCV32IMAC
    --cpu-type vexiiriscv --cpu-variant standard
    --with-isa a --with-isa c
    # DMA port for DPU
    --with-coherent-dma
    # Peripherals
    --with-ethernet
    --with-spi-flash
    # Netboot
    --tftp-port 1069
    # Register map for PAC
    --soc-json "${BUILD}/csr.json"
    --csr-svd "${BUILD}/csr.svd"
    # Clock rates
    --sys-clk-freq 300e6
    --uart-baudrate 921600
)
python3 -m soc."${BOARD}_target" --build "${ARGS[@]}"

# Check for errors
grep "All user specified timing constraints are met" "${BUILD}/gateware/${BOARD}_platform_timing.rpt"
! grep "ERROR:" "${BUILD}/gateware/vivado.log" || exit 1
grep "CRITICAL WARNING:" "${BUILD}/gateware/vivado.log" || true

# Copy output
cp "${BUILD}/gateware/${BOARD}_platform.bin" "${BUILD}/gateware/${BOARD}_platform.bit" "${TARGET}/"
