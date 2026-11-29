#!/bin/bash
set -eEuxo pipefail

GATEWARE=$(realpath "${1}")
cd "$(dirname "$0")"

# Cleanup
rm -rf src device.x
# Generate code
svd2rust -i "${GATEWARE}/csr.svd" --target riscv --edition 2024 --impl-debug
# Split code
form -i lib.rs -o src/
rm lib.rs
# Format code
cargo fmt
# Copy data
cp "${GATEWARE}/software/include/generated/regions.ld" device.x
jq -r '.memories | keys[] | "_" + . + "_START = ORIGIN(" + . + "); _" + . + "_END = ORIGIN(" + . + ") + LENGTH(" + . + ");"' < "${GATEWARE}/csr.json" >> device.x
