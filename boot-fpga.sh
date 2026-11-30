#!/bin/bash
set -eEuxo pipefail

BOARD=tqtt

TCL=$(mktemp)
trap 'rm -- "$TCL"' EXIT

cat > "$TCL" <<EOF
open_hw_manager
connect_hw_server
open_hw_target
set_property PROGRAM.FILE "gateware/build/${BOARD}_platform/gateware/${BOARD}_platform.bit" [lindex [get_hw_devices] 0]
program_hw_devices [lindex [get_hw_devices] 0]
quit
EOF

/opt/Xilinx/2025.2/Vivado/bin/vivado -mode tcl -nolog -nojournal -source "$TCL"
