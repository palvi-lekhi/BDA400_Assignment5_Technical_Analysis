# Run from this folder:  source("run_all_tests.R")   (or Rscript run_all_tests.R)
for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi", "stoch_rsi", "crossover", "crossunder")) {
  source(paste0(f, ".R"))
}

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
cat("SMA(3):\n");  print(sma(data, 3))
cat("EMA(3):\n");  print(ema(data, 3))
cat("MACD:\n");    print(macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2))
cat("stdev:\n");   print(stdev(data))
cat("linreg:\n");  print(linreg(data, 5, 0))
p <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
cat("RSI(5):\n");  print(rsi(p, 5))
cat("StochRSI:\n"); print(stoch_rsi(p, period = 3, k_period = 2, d_period = 2))
a1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
a2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
cat("crossover:\n");  print(crossover(a1, a2))
cat("crossunder:\n"); print(crossunder(a1, a2))

# Sanity checks against base R
stopifnot(all.equal(sma(data, 3), as.numeric(stats::filter(data, rep(1/3, 3)))[2:8]))
stopifnot(all.equal(stdev(data), sqrt(mean((data - mean(data))^2))))
cat("All checks passed\n")
