# Relative Strength Index (RSI) with Wilder's smoothing - base R only
# Follows the assignment pseudocode.
rsi <- function(data, period) {
  if (length(data) <= period) {
    stop("Data length must be greater than the period")
  }

  # Calculate the differences between consecutive data points
  diff_values <- data[-1] - data[-length(data)]

  # Initialize two vectors to store the gains and losses (zeros, not empty)
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Average gain / loss over the first 'period' differences
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])

  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA_real_, length(data))

  # Calculate RSI values using Wilder's smoothing method
  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    rs <- avg_gain / avg_loss
    rsi_values[i] <- 100 - (100 / (1 + rs))
  }

  return(rsi_values)
}

# Example
# data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# print(rsi(data, period = 5))
