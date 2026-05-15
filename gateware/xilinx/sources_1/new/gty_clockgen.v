module gty_clockgen (
    input  wire prgdiv_done,
    input  wire pma_done,
    input  wire outclk,
    output wire usrclk,
    output wire active
);

  wire reset_async;
  assign reset_async = ~(prgdiv_done && pma_done);

  BUFG_GT bufg (
      .CE     (1'b1),
      .CEMASK (1'b0),
      .CLR    (reset_async),
      .CLRMASK(1'b0),
      .DIV    (0),
      .I      (outclk),
      .O      (usrclk)
  );
  (* ASYNC_REG = "TRUE" *)reg active_meta = 1'b0;
  (* ASYNC_REG = "TRUE" *)reg active_reg = 1'b0;
  always @(posedge usrclk, posedge reset_async) begin
    if (reset_async) begin
      active_meta <= 1'b0;
      active_reg  <= 1'b0;
    end else begin
      active_meta <= 1'b1;
      active_reg  <= active_meta;
    end
  end

  assign active = active_reg;

endmodule
