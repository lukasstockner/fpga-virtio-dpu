#!/bin/bash
set -eEuxo pipefail

BOARD=tqtt
FLASH=mt25qu128-spi-x1_x2_x4

TCL=$(mktemp)
trap 'rm -- "$TCL"' EXIT

cat > "$TCL" <<EOF
open_hw_manager
connect_hw_server
open_hw_target

current_hw_device [lindex [get_hw_devices] 0]

create_hw_cfgmem -hw_device [current_hw_device] [lindex [get_cfgmem_parts {${FLASH}}] 0]

set_property PROGRAM.BLANK_CHECK 0 [current_hw_cfgmem]
set_property PROGRAM.ERASE 1 [current_hw_cfgmem]
set_property PROGRAM.CFG_PROGRAM 1 [current_hw_cfgmem]
set_property PROGRAM.VERIFY 1 [current_hw_cfgmem]
set_property PROGRAM.CHECKSUM 0 [current_hw_cfgmem]
set_property PROGRAM.ADDRESS_RANGE {use_file} [current_hw_cfgmem]
set_property PROGRAM.FILES [list "gateware/build/${BOARD}_platform/gateware/${BOARD}_platform.bin" ] [current_hw_cfgmem]
set_property PROGRAM.PRM_FILE {} [current_hw_cfgmem]
set_property PROGRAM.UNUSED_PIN_TERMINATION {pull-none} [current_hw_cfgmem]

create_hw_bitstream -hw_device [current_hw_device] [get_property PROGRAM.HW_CFGMEM_BITFILE [current_hw_device]]
program_hw_devices [current_hw_device]
refresh_hw_device [current_hw_device]
program_hw_cfgmem -hw_cfgmem [ get_property PROGRAM.HW_CFGMEM [current_hw_device]]
boot_hw_device -verbose [current_hw_device]
close_hw_target
close_hw_manager
quit
EOF

/opt/Xilinx/2025.2/Vivado/bin/vivado -mode tcl -nolog -nojournal -source "$TCL"
