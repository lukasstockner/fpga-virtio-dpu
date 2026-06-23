- PMA Reset command (asserted long) or system clock domain reset
-> Lane clock domain reset
-> gtwiz_reset_all_in

-> Assert QPLL reset and gttxreset
-> Deassert QPLL reset
-> QPLL locks
-> Reset Wizard resumes
-> Deassert gttxreset
-> Eventually (after GTY internal reset logic) txpmaresetdone_out and txprgdivresetdone_out go high
-> async_reset goes low
-> txClockDomain leaves reset, tx_clock_active goes high
-> Reset Wizard resumes
-> Eventually asserts reset_tx_done
-> Signal is registered, asserts tx_running and tx.ready

-> Briefly assert gtrxreset
-> Eventually (after GTY internal reset logic) rxpmaresetdone_out and rxprgdivresetdone_out go high
-> async_reset goes low
-> rxClockDomain leaves reset, rx_clock_active goes high
-> Reset Wizard resumes
-> Eventually asserts reset_rx_done
-> Signal is registered, asserts rx_running and blockLock.io.running
-> blockLock.io.locked goes high
-> rx.valid is asserted
...