# BDA400 Assignment 5 | AI-assisted reference implementation
macd <- function(data, short_period, long_period, signal_period) {
  if (short_period >= long_period) stop("Short period must be smaller than long period")
  macd_line <- ema(data, short_period)-ema(data, long_period)
  signal_line <- ema(macd_line, signal_period)
  list(macd_line=macd_line, signal_line=signal_line, histogram=macd_line-signal_line)
}
