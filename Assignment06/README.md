# Assignment 6 — Portfolio Visualization

The self-contained `app.R` uses Shiny, ggplot2 and quantmod. Install these packages in an R environment and run `shiny::runApp(".")` from this folder. An evaluator can run the app in Posit Cloud or local R. Yahoo Finance is the live historical source; no fabricated fallback is used.

Choose a stock, date range, Daily/Weekly/Monthly bars and Line/Candlestick/Area chart. Toggle Moving Averages, RSI and MACD independently. MA lines overlay price; RSI and MACD use date-matched panels because their units differ. The default 20/50-bar crossing rule emits Buy only on an upward crossing, Sell on a downward crossing, and Hold otherwise. Parameters can be changed; short ranges may not produce enough bars. CSV export includes indicator values and signals.

AI assistance: ChatGPT GPT-6.2 generated this reference code and documentation on November 28, 2026. R/Shiny execution and live Yahoo retrieval have not been verified in the preparation environment. No screenshots or successful runtime claims are made.
