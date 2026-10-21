SIM = verilator
VERILOG_SOURCES += ../../gen/sim/BlockDecoder3.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = BlockDecoder3
EXTRA_ARGS += --trace --trace-structs

include $(shell cocotb-config --makefiles)/Makefile.sim
