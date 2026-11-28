# BDA400 Assignment 5 | AI-assisted reference implementation
stdev <- function(data) {
  if (!length(data)) stop("Data must not be empty")
  center <- sum(data)/length(data)
  sqrt(sum((data-center)^2)/length(data))
}
