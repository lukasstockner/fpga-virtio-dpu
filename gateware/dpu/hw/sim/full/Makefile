SIM = verilator
VERILOG_SOURCES += ../../gen/sim/full/DUT.v ip.v lane_a.v lane_b.v lane_c.v lane_d.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = DUT
# EXTRA_ARGS += --trace --trace-structs --trace-fst
CUSTOM_SIM_DEPS += copy_bin

include $(shell cocotb-config --makefiles)/Makefile.sim

.PHONY: copy_bin
copy_bin:
	cp ../../gen/sim/full/*.bin .
