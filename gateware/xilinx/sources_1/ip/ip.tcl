import_ip ../../../../playground/loopback/loopback.srcs/sources_1/ip/ddr4_0/ddr4_0.xci
import_ip ../../../../playground/loopback/loopback.srcs/sources_1/ip/gty_qsfp_a/gty_qsfp_a.xci
import_ip ../../../../playground/loopback/loopback.srcs/sources_1/ip/gty_qsfp_b/gty_qsfp_b.xci
import_ip ../../../../playground/loopback/loopback.srcs/sources_1/ip/gty_qsfp_c/gty_qsfp_c.xci
import_ip ../../../../playground/loopback/loopback.srcs/sources_1/ip/gty_qsfp_d/gty_qsfp_d.xci
import_ip ../../../../playground/loopback/loopback.srcs/sources_1/ip/pcie_1/pcie.xci

generate_target all [get_ips ddr4_0]
generate_target all [get_ips gty_qsfp_a]
generate_target all [get_ips gty_qsfp_b]
generate_target all [get_ips gty_qsfp_c]
generate_target all [get_ips gty_qsfp_d]
generate_target all [get_ips pcie]
