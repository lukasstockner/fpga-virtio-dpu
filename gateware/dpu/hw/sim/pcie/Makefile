SIM = verilator
VERILOG_SOURCES += ../../gen/sim/pcie/PcieSystem.v ip.v
COCOTB_TEST_MODULES = test
COCOTB_TOPLEVEL = PcieSystem
EXTRA_ARGS += --trace --trace-structs
CUSTOM_SIM_DEPS += copy_bin

include $(shell cocotb-config --makefiles)/Makefile.sim

.PHONY: copy_bin
copy_bin:
	cp ../../gen/sim/pcie/*.bin .
