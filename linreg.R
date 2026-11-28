# Simple Linear Regression over a window of a series - base R only
# Window selection follows the assignment pseudocode exactly:
#   start_index = max(1, n - regressionLength + regressionOffset)
#   end_index   = min(n, n - regressionOffset)
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  # Calculate the total number of elements in the regressionSource
  n <- length(regressionSource)

  # Check if regressionLength is greater than the number of elements
  if (regressionLength > n) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }

  # Check if regressionOffset is greater than or equal to regressionLength
  if (regressionOffset >= regressionLength) {
    stop("regressionOffset must be less than regressionLength")
  }

  # Calculate the starting and ending index for the regressionSource
  start_index <- max(1, n - regressionLength + regressionOffset)
  end_index   <- min(n, n - regressionOffset)

  # Extract the relevant portion of regressionSource
  source_subset <- regressionSource[start_index:end_index]

  # Calculate the index values for the regression points
  index_values <- 1:length(source_subset)

  # Sums and means
  sum_index   <- sum(index_values)
  sum_source  <- sum(source_subset)
  mean_index  <- mean(index_values)
  mean_source <- mean(source_subset)

  # Numerator and denominator for the regression formula
  numerator   <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)

  # Slope and intercept
  slope     <- numerator / denominator
  intercept <- mean_source - slope * mean_index

  # Predicted values
  predicted_values <- slope * index_values + intercept

  # Return the slope, intercept, and predicted values as a list
  result <- list(
    slope            = slope,
    intercept        = intercept,
    predicted_values = predicted_values
  )
  return(result)
}

# Example
# x <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# print(linreg(x, regressionLength = 5, regressionOffset = 0))
