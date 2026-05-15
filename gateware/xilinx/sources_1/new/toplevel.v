`timescale 1ns / 1ps

// NOTE: OUTDATED

module toplevel (
    output [7:0] leds,
    input [3:0] buttons,
    input clk50mhz,
    input qsfp_refclk_p,
    input qsfp_refclk_n,
    input [3:0] qsfp_rx_p,
    input [3:0] qsfp_rx_n,
    output [3:0] qsfp_tx_p,
    output [3:0] qsfp_tx_n
);

  // Application clock buffer
  wire app_clk;
  BUFG buf_app_clk (
      .I(clk50mhz),
      .O(app_clk)
  );

  // Reset
  reg did_reset_poweron = 1'b0;
  reg reset_poweron = 1'b0;
  always @(posedge clk50mhz) begin
    reset_poweron <= 1'b0;
    if (!did_reset_poweron) begin
      reset_poweron <= 1'b1;
      did_reset_poweron <= 1'b1;
    end
  end
  wire reset_btn;
  wire reset_vio;
  wire reset_all;
  IBUF buf_reset_btn (
      .I(buttons[0]),
      .O(reset_btn)
  );
  assign reset_all = reset_btn || reset_vio || reset_poweron;

  // 156.25MHz Ref Clock buffer
  wire qsfp_refclk;
  IBUFDS_GTE4 #(
      .REFCLK_EN_TX_PATH (1'b0),
      .REFCLK_HROW_CK_SEL(2'b00),
      .REFCLK_ICNTL_RX   (2'b00)
  ) buf_qsfp_refclk (
      .I    (qsfp_refclk_p),
      .IB   (qsfp_refclk_n),
      .CEB  (1'b0),
      .O    (qsfp_refclk),
      .ODIV2()
  );

  wire qpll0_clk;
  wire qpll0_refclk;
  wire qpll0_lock;
  gty_common gty_common (
      .qpll0_refclk   (qsfp_refclk),
      .qpll0_reset    (qpll0_reset),
      .qpll0_lock     (qpll0_lock),
      .qpll0_outclk   (qpll0_clk),
      .qpll0_outrefclk(qpll0_refclk)
  );

  wire [ 3:0] rx_block_lock;
  wire [47:0] status_locked_for_a;
  wire [47:0] status_locked_for_b;
  wire [47:0] status_locked_for_c;
  wire [47:0] status_locked_for_d;
  wire [47:0] status_unlocked_for_a;
  wire [47:0] status_unlocked_for_b;
  wire [47:0] status_unlocked_for_c;
  wire [47:0] status_unlocked_for_d;
  wire [ 7:0] status_is_idle_a;
  wire [ 7:0] status_is_idle_b;
  wire [ 7:0] status_is_idle_c;
  wire [ 7:0] status_is_idle_d;
  wire [ 3:0] config_idle_pattern_a;
  wire [ 3:0] config_idle_pattern_b;
  wire [ 3:0] config_idle_pattern_c;
  wire [ 3:0] config_idle_pattern_d;
  vio vio (
      .clk(app_clk),
      .probe_in0(0),
      .probe_in1(0),
      .probe_in2(rx_block_lock),
      .probe_in3(0),
      .probe_in4(status_locked_for_a),
      .probe_in5(status_locked_for_b),
      .probe_in6(status_locked_for_c),
      .probe_in7(status_locked_for_d),
      .probe_in8(status_unlocked_for_a),
      .probe_in9(status_unlocked_for_b),
      .probe_in10(status_unlocked_for_c),
      .probe_in11(status_unlocked_for_d),
      .probe_in12(status_is_idle_a),
      .probe_in13(status_is_idle_b),
      .probe_in14(status_is_idle_c),
      .probe_in15(status_is_idle_d),
      .probe_out0(reset_vio),
      .probe_out1(config_idle_pattern_a),
      .probe_out2(config_idle_pattern_b),
      .probe_out3(config_idle_pattern_c),
      .probe_out4(config_idle_pattern_d)
  );

  assign leds = {
    rx_block_lock, |status_is_idle_d, |status_is_idle_c, |status_is_idle_b, |status_is_idle_a
  };

  LaneA lane_a (
      .gty_rx_p           (qsfp_rx_p[0]),
      .gty_rx_n           (qsfp_rx_n[0]),
      .gty_tx_p           (qsfp_tx_p[0]),
      .gty_tx_n           (qsfp_tx_n[0]),
      .qpll0_clk          (qpll0_clk),
      .qpll0_refclk       (qpll0_refclk),
      .qpll0_lock         (qpll0_lock),
      .qpll0_reset        (qpll0_reset),
      .reset              (reset_all),
      .clk                (app_clk),
      .status_locked_for  (status_locked_for_a),
      .status_unlocked_for(status_unlocked_for_a),
      .status_is_idle     (status_is_idle_a),
      .config_idle_pattern(config_idle_pattern_a),
      .status_lock        (rx_block_lock[0]),
      .tx_running         (),
      .tx_header          (),
      .tx_data            (),
      .rx_running         (),
      .rx_header          (),
      .rx_data            (),
      .rx_block_lock      ()
  );

  LaneB lane_b (
      .gty_rx_p           (qsfp_rx_p[1]),
      .gty_rx_n           (qsfp_rx_n[1]),
      .gty_tx_p           (qsfp_tx_p[1]),
      .gty_tx_n           (qsfp_tx_n[1]),
      .qpll0_clk          (qpll0_clk),
      .qpll0_refclk       (qpll0_refclk),
      .qpll0_lock         (qpll0_lock),
      .qpll0_reset        (),
      .reset              (reset_all),
      .clk                (app_clk),
      .status_locked_for  (status_locked_for_b),
      .status_unlocked_for(status_unlocked_for_b),
      .status_is_idle     (status_is_idle_b),
      .config_idle_pattern(config_idle_pattern_b),
      .status_lock        (rx_block_lock[1]),
      .tx_running         (),
      .tx_header          (),
      .tx_data            (),
      .rx_running         (),
      .rx_header          (),
      .rx_data            (),
      .rx_block_lock      ()
  );

  LaneC lane_c (
      .gty_rx_p           (qsfp_rx_p[2]),
      .gty_rx_n           (qsfp_rx_n[2]),
      .gty_tx_p           (qsfp_tx_p[2]),
      .gty_tx_n           (qsfp_tx_n[2]),
      .qpll0_clk          (qpll0_clk),
      .qpll0_refclk       (qpll0_refclk),
      .qpll0_lock         (qpll0_lock),
      .qpll0_reset        (),
      .reset              (reset_all),
      .clk                (app_clk),
      .status_locked_for  (status_locked_for_c),
      .status_unlocked_for(status_unlocked_for_c),
      .status_is_idle     (status_is_idle_c),
      .config_idle_pattern(config_idle_pattern_c),
      .status_lock        (rx_block_lock[2]),
      .tx_running         (),
      .tx_header          (),
      .tx_data            (),
      .rx_running         (),
      .rx_header          (),
      .rx_data            (),
      .rx_block_lock      ()
  );

  LaneD lane_d (
      .gty_rx_p           (qsfp_rx_p[3]),
      .gty_rx_n           (qsfp_rx_n[3]),
      .gty_tx_p           (qsfp_tx_p[3]),
      .gty_tx_n           (qsfp_tx_n[3]),
      .qpll0_clk          (qpll0_clk),
      .qpll0_refclk       (qpll0_refclk),
      .qpll0_lock         (qpll0_lock),
      .qpll0_reset        (),
      .reset              (reset_all),
      .clk                (app_clk),
      .status_locked_for  (status_locked_for_d),
      .status_unlocked_for(status_unlocked_for_d),
      .status_is_idle     (status_is_idle_d),
      .config_idle_pattern(config_idle_pattern_d),
      .status_lock        (rx_block_lock[3]),
      .tx_running         (),
      .tx_header          (),
      .tx_data            (),
      .rx_running         (),
      .rx_header          (),
      .rx_data            (),
      .rx_block_lock      ()
  );

endmodule
