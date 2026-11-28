# BDA400 Assignment 5 | AI-assisted reference implementation
stoch_rsi <- function(data, period, k_period, d_period) {
  if (any(!is.finite(c(k_period,d_period))) || any(c(k_period,d_period)<1) || any(c(k_period,d_period)!=floor(c(k_period,d_period)))) stop("Invalid smoothing period")
  values <- rsi(data, period)
  raw <- rep(NA_real_, length(values)); valid <- is.finite(values)
  # The assignment pseudocode normalizes across the entire RSI vector.
  if (any(valid)) {
    low <- min(values[valid]); high <- max(values[valid])
    raw[valid] <- if (high==low) 0 else (values[valid]-low)/(high-low)
  }
  k_line <- if (length(raw)>=k_period) sma(raw,k_period) else numeric(0)
  d_line <- if (length(k_line)>=d_period) sma(k_line,d_period) else numeric(0)
  list(k_line=k_line,d_line=d_line)
}
