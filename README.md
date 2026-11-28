# Assignment 02 — reference results

AI assistance: ChatGPT GPT-6.2 prepared scripts and calculated these reference outputs using Python/pandas, not R. R execution and local installation are not verified.

The reference outputs cover December 1–31, 2025 (22 trading sessions), rather than the full calendar year configured in the original R scripts. Published closing prices are rounded to cents and may reflect provider adjustments; exact modes apply only to those published values. The sample standard deviation uses n−1; SMA20 is the mean of the last 20 observations. The first 19 SMA values are undefined. No OHLCV or volume is asserted in these reference files.

The original R scripts are included separately; they download full-year Yahoo Finance data with quantmod, so their results will differ. These files are not evidence of running RStudio.

## Data sources
- AAPL: https://www.statmuse.com/money/ask/the-apple-stock-price-historical-december-2025
- MSFT: https://www.statmuse.com/money/ask/msft-stock-price-in-december-2025
- NVDA: https://www.statmuse.com/money/ask/nvda-stock-price-in-december-2025
- AMZN: https://www.statmuse.com/money/ask/amazon-stock-price-december
- GOOGL: https://www.statmuse.com/money/ask/googl-stock-price-in-december-2025
