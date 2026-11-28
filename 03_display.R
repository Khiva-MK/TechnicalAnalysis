# Run from the Assignment02 directory after installing packages.
source("02_functions.R")
stock_data <- load_stock_data()
results <- lapply(stock_data, calculate_statistics)
summary_table <- do.call(rbind, lapply(names(results), function(s)
  data.frame(Symbol = s, results[[s]]$statistics, row.names = NULL)))
print(summary_table, row.names = FALSE)
dir.create("output", showWarnings = FALSE)
write.csv(summary_table, "output/statistics.csv", row.names = FALSE)
for (s in names(results)) {
  d <- results[[s]]$data
  cat("\n", s, " - first six observations\n")
  print(head(d))
  write.csv(d, file.path("output", paste0(s, "_prices.csv")), row.names = FALSE)
  png(file.path("output", paste0(s, "_chart.png")), width = 1200, height = 800, res = 120)
  par(mfrow = c(2, 1), mar = c(4, 4, 3, 1))
  plot(d$Date, d$Close, type = "l", col = "#173B65", main = paste(s, "Daily closing price"), xlab = "Date", ylab = "USD")
  lines(d$Date, d$SMA20, col = "#C34E24", lwd = 2)
  legend("topleft", c("Close", "20-day SMA"), col = c("#173B65", "#C34E24"), lty = 1, bty = "n")
  plot(d$Date, d$Volume, type = "h", col = "#687D90", main = "Trading volume", xlab = "Date", ylab = "Shares")
  dev.off()
  if (interactive()) View(d, title = paste(s, "Stock data"))
}
cat("\nOutput saved to the output folder.\n")
