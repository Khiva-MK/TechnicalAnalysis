# Import daily OHLCV prices from Yahoo Finance into named data frames.
load_stock_data <- function(file = "portfolio.txt", from = "2025-01-01", to = "2026-01-01") {
  symbols <- unique(toupper(trimws(readLines(file, warn = FALSE))))
  symbols <- symbols[nzchar(symbols)]
  if (!length(symbols)) stop("Portfolio is empty")
  result <- setNames(vector("list", length(symbols)), symbols)
  for (symbol in symbols) {
    x <- tryCatch(quantmod::getSymbols(symbol, src = "yahoo", from = from,
      to = to, auto.assign = FALSE), error = function(e)
        stop(sprintf("Download failed for %s: %s", symbol, conditionMessage(e))))
    result[[symbol]] <- data.frame(Date = as.Date(zoo::index(x)),
      Open = as.numeric(quantmod::Op(x)), High = as.numeric(quantmod::Hi(x)),
      Low = as.numeric(quantmod::Lo(x)), Close = as.numeric(quantmod::Cl(x)),
      Volume = as.numeric(quantmod::Vo(x)), Adjusted = as.numeric(quantmod::Ad(x)))
  }
  result
}

# Exact-value statistical mode; NA means no repeated value.
statistical_mode <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  u <- sort(unique(x)); counts <- tabulate(match(x, u))
  if (max(counts) == 1L) return(NA_real_)
  u[counts == max(counts)]
}

calculate_statistics <- function(stock, window = 20L) {
  x <- stock$Close
  if (length(x) < window || any(!is.finite(x))) stop("Insufficient or missing close prices")
  stock$SMA20 <- as.numeric(TTR::SMA(x, n = window))
  modes <- statistical_mode(x)
  summary <- data.frame(Observations = length(x), Mean = mean(x),
    Mode = if (all(is.na(modes))) "No repeated value" else paste(modes, collapse = ", "),
    Median = median(x), SD = sd(x), Latest_SMA = tail(stock$SMA20, 1))
  list(data = stock, statistics = summary)
}
