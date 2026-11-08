SIM = verilator
VERILOG_SOURCES += ../../gen/sim/FCSPostAligner.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = FCSPostAligner
EXTRA_ARGS += --trace --trace-structs

include $(shell cocotb-config --makefiles)/Makefile.sim
