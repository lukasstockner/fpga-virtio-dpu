#!/bin/bash
set -eEuxo pipefail

export LITEX_ENV_VIVADO=/opt/Xilinx/2025.2/Vivado
export PATH=$PATH:~/.cargo/bin

# Set up venv
if [ -d .venv ]; then
    source .venv/bin/activate
else
    python3 -m venv .venv
    source .venv/bin/activate
    pip install -r gateware/soc/requirements.txt
fi

# Build gateware
gateware/build.sh tqtt

# Build firmware
firmware/pac/generate.sh gateware/build/tqtt_platform
(cd firmware; cargo build --bin dpu-fw)
