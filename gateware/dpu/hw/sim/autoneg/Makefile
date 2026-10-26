SIM = verilator
VERILOG_SOURCES += ../../gen/sim/autoneg/AutonegDUT.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = AutonegDUT
EXTRA_ARGS += --trace --trace-structs

include $(shell cocotb-config --makefiles)/Makefile.sim
