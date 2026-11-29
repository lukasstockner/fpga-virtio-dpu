#!/bin/bash
set -eEuxo pipefail

export LITEX_ENV_VIVADO=/opt/Xilinx/2025.2/Vivado
export PATH=$PATH:~/.cargo/bin

# Build gateware
gateware/build.sh tqtt

# Build firmware
firmware/pac/generate.sh gateware/build/tqtt_platform
(cd firmware; cargo build)
