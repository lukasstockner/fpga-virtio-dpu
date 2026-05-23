SIM = verilator
VERILOG_SOURCES += ../../gen/synth/QSFP.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = QSFP
EXTRA_ARGS += --trace --trace-structs

include $(shell cocotb-config --makefiles)/Makefile.sim
