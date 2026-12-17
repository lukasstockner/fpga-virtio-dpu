#!/bin/bash
set -eEuxo pipefail

(cd firmware; cargo build --bin dpu-fw)

TFTP=$(mktemp -d)
trap 'rm -r -- "$TFTP"' EXIT

# Create bin file
riscv64-elf-objcopy firmware/target/riscv32imac-unknown-none-elf/debug/dpu-fw -O binary "${TFTP}/boot.bin"
cd "${TFTP}"
uftpd -o ftp=0 -o tftp=1069 -n .
