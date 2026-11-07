module gty_qsfp_b
(
    input          gtwiz_userclk_tx_active_in,
    input          gtwiz_userclk_rx_active_in,

    input          gtwiz_reset_clk_freerun_in,
    input          gtwiz_reset_all_in,
    input          gtwiz_reset_tx_pll_and_datapath_in,
    input          gtwiz_reset_tx_datapath_in,
    input          gtwiz_reset_rx_pll_and_datapath_in,
    input          gtwiz_reset_rx_datapath_in,
    input          gtwiz_reset_qpll0lock_in,
    output         gtwiz_reset_rx_cdr_stable_out,
    output         gtwiz_reset_tx_done_out,
    output         gtwiz_reset_rx_done_out,
    output         gtwiz_reset_qpll0reset_out,

    input [9:0]    drpaddr_in,
    input          drpclk_in,
    input [15:0]   drpdi_in,
    input          drpen_in,
    input          drpwe_in,
    output [15:0]  drpdo_out,
    output         drprdy_out,

    input          eyescantrigger_in,
    output         eyescandataerror_out,

    input [2:0]    loopback_in,

    output         gtpowergood_out,

    output         gtytxn_out,
    output         gtytxp_out,
    input          gtyrxn_in,
    input          gtyrxp_in,

    input          qpll0clk_in,
    input          qpll0refclk_in,
    input          qpll1clk_in,
    input          qpll1refclk_in,

    output [127:0] rxdata_out,
    output [1:0]   rxdatavalid_out,
    output [5:0]   rxheader_out,
    output [1:0]   rxheadervalid_out,
    output [1:0]   rxstartofseq_out,
    input          rxgearboxslip_in,
    input          rxusrclk_in,
    input          rxusrclk2_in,
    output         rxoutclk_out,
    output         rxpmaresetdone_out,
    output         rxprgdivresetdone_out,

    input          eyescanreset_in,
    input          gtrxresetsel_in,
    output         rxresetdone_out,

    input [127:0]  txdata_in,
    input [5:0]    txheader_in,
    input [6:0]    txsequence_in,
    input          txusrclk_in,
    input          txusrclk2_in,
    output         txoutclk_out,
    output         txpmaresetdone_out,
    output         txprgdivresetdone_out
);

endmodule
