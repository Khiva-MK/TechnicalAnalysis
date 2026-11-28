# BDA400 Assignment 5 | AI-assisted reference implementation
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  n <- length(regressionSource)
  if (regressionLength > n || regressionLength < 2 || regressionLength != floor(regressionLength)) stop("Invalid regressionLength")
  if (regressionOffset < 0 || regressionOffset >= regressionLength || regressionOffset != floor(regressionOffset)) stop("Invalid regressionOffset")
  # Preserve the exact window convention from the supplied pseudocode.
  first <- max(1, n-regressionLength+regressionOffset)
  last <- min(n, n-regressionOffset)
  if (last-first < 1) stop("Regression window must contain two or more points")
  y <- regressionSource[first:last]; x <- seq_along(y)
  slope <- sum((x-mean(x))*(y-mean(y)))/sum((x-mean(x))^2)
  intercept <- mean(y)-slope*mean(x)
  list(slope=slope, intercept=intercept, predicted_values=slope*x+intercept)
}
