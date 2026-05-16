SIM = verilator
VERILOG_SOURCES += ../gen/sim/*.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = Simulation
EXTRA_ARGS += --trace --trace-structs

include $(shell cocotb-config --makefiles)/Makefile.sim
