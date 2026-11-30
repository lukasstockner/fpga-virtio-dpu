set saved_inst [current_instance .]
current_instance
foreach mem [get_cells -filter {ORIG_REF_NAME==QSFP_Ram_1w_1rs} -hier] {
    set ram [get_cells -quiet "$mem/*" -filter { PRIMITIVE_SUBGROUP == LUTRAM }]
    set clk_pin [get_pins -quiet -of_objects $ram -filter {NAME=~*/WCLK}]
    set clk [get_clocks -quiet -of $clk_pin]
    set read [get_cells -quiet "$mem/ram_cdc_rd_data_reg*" -filter { PRIMITIVE_GROUP == REGISTER }]
    if {$clk != "" && $read != ""} {
        puts "INFO Adding CDC LUTRAM false path on $clk for $read"
        set_false_path -setup -hold -from $clk -to $read
    }
}
current_instance $saved_inst
