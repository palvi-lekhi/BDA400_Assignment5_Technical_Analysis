# Stochastic RSI - base R only. Depends on rsi() and sma().
if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  # Calculate the StochRSI (min/max ignore the leading NAs)
  min_rsi <- min(rsi_values, na.rm = TRUE)
  max_rsi <- max(rsi_values, na.rm = TRUE)
  k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)

  # Helper: SMA that skips leading NAs and pads the result back to full length
  padded_sma <- function(x, p) {
    first <- which(!is.na(x))[1]
    valid <- x[first:length(x)]
    if (length(valid) < p) stop("Not enough non-NA values for the requested period")
    c(rep(NA_real_, length(x) - length(valid) + p - 1), sma(valid, p))
  }

  # %K line (SMA of StochRSI) and %D line (SMA of %K)
  k_line <- padded_sma(k_values, k_period)
  d_line <- padded_sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}

# Example (needs enough data: length > period + k_period + d_period - 2)
# data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# print(stoch_rsi(data, period = 3, k_period = 2, d_period = 2))
