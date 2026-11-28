# BDA400 Assignment 5 | AI-assisted reference implementation
rsi <- function(data, period) {
  if (length(period) != 1 || !is.finite(period) || period < 1 || period != floor(period)) stop("Invalid period")
  n <- length(data); out <- rep(NA_real_, n)
  if (n <= period) return(out)
  changes <- diff(data); gains <- pmax(changes,0); losses <- pmax(-changes,0)
  avg_gain <- mean(gains[seq_len(period)]); avg_loss <- mean(losses[seq_len(period)])
  # Seed once; subsequent observations receive Wilder smoothing.
  for (i in (period+1):n) {
    if (i > period+1) {
      avg_gain <- (avg_gain*(period-1)+gains[i-1])/period
      avg_loss <- (avg_loss*(period-1)+losses[i-1])/period
    }
    out[i] <- if (avg_loss==0) { if (avg_gain==0) 50 else 100 } else 100-100/(1+avg_gain/avg_loss)
  }
  out
}
