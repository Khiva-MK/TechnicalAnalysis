# BDA400 Assignment 5 | AI-assisted reference implementation
ema <- function(data, period) {
  if (length(period) != 1 || !is.finite(period) || period < 1 || period != floor(period)) stop("Invalid period")
  out <- numeric(length(data))
  if (!length(data)) return(out)
  alpha <- 2/(period+1)
  out[1] <- data[1]
  if (length(data)>1) for (i in 2:length(data)) out[i] <- out[i-1]+alpha*(data[i]-out[i-1])
  out
}
