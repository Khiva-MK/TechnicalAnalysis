# Assignment 5 — Technical Analysis Development

Nine separate indicator scripts implement the supplied signatures using core R, without technical-indicator libraries. `load_indicators.R` sources them in dependency order. From this folder, `Rscript test_indicators.R` runs deterministic assertions. `portfolio_analysis.R` supplies optional Yahoo Finance ingestion and date/time-frame/RSI filtering; only ingestion requires quantmod (and its zoo dependency).

## Specification decisions
- SMA returns compact windows; EMA starts at the first observation.
- Standard deviation uses population denominator n.
- Regression preserves the assignment's unusual window indexing; degenerate windows are rejected.
- RSI seeds Wilder averages once, avoiding double-counting the first window; flat data returns 50.
- StochRSI follows the supplied global normalization pseudocode, not the alternative rolling description. This can use future observations, so it is not used for trading signals. Missing warm-up observations are retained in compact smoothed outputs.
- Crossover and crossunder follow the pseudocode's character outputs (Up/Down/None and True/False/None), rather than the contradictory Boolean prose.

AI assistance: ChatGPT GPT-6.2 generated the reference implementation and documentation on November 28, 2026. R was unavailable in the preparation environment; tests are supplied but not executed. No live data retrieval or student verification is claimed.
