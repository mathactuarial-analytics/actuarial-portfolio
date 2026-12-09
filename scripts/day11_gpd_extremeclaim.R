claims <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claim_amount <- claims$ClaimAmount[
  is.finite(claims$ClaimAmount) &
    claims$ClaimAmount > 0
]

length(claim_amount)

# Use the 95th percentile as our initial exploratory threshold
threshold <- as.numeric(
  quantile(claim_amount, 0.95)
)

# Extract claims strictly above threshold
large_claims <- claim_amount[
  claim_amount > threshold
]

# Calculate excess amounts above threshold
excesses <- large_claims - threshold

# Print basic information
cat("Selected threshold:", threshold, "\n")
cat("Number of large claims:", length(large_claims), "\n")
cat("Number of excess observations:", length(excesses), "\n")

# We estimate two parameters:
# xi = shape parameter
# beta = scale parameter

gpd_negative_loglik <- function(parameters, data) {
  
  xi <- parameters[1]
  beta <- exp(parameters[2])
  
  # Reject parameter values that create an invalid distribution
  if (!is.finite(beta) || beta <= 0) {
    return(1e100)
  }
  
  # Handle the exponential limit when xi is approximately zero
  if (abs(xi) < 1e-6) {
    return(
      length(data) * log(beta) +
        sum(data) / beta
    )
  }
  
  # GPD support condition
  support <- 1 + xi * data / beta
  
  if (any(support <= 0) || any(!is.finite(support))) {
    return(1e100)
  }
  
  # Negative log-likelihood
  n <- length(data)
  
  log_likelihood <- -n * log(beta) -
    (1 / xi + 1) * sum(log(support))
  
  return(-log_likelihood)
}

# Initial starting values:
# xi = 0.1 is a reasonable exploratory starting value

starting_values <- c(
  0.1,
  log(mean(excesses))
)

# Estimate parameters using maximum likelihood
gpd_fit <- optim(
  par = starting_values,
  fn = gpd_negative_loglik,
  data = excesses,
  method = "L-BFGS-B",
  lower = c(-0.49, log(0.001)),
  upper = c(2, log(10000000)),
  hessian = TRUE
)

# Extract estimated parameters.
gpd_shape <- gpd_fit$par[1]
gpd_scale <- exp(gpd_fit$par[2])

# Print estimation results.
cat("\nGPD MODEL RESULTS\n")
cat("-------------------------\n")
cat("Shape parameter:", gpd_shape, "\n")
cat("Scale parameter:", gpd_scale, "\n")
cat("Negative log-likelihood:", gpd_fit$value, "\n")
cat("Optimizer convergence code:", gpd_fit$convergence, "\n")

probabilities <- c(
  0.50, 0.75, 0.90, 0.95, 0.99, 0.995, 0.999
)

# Calculate GPD quantiles
if (abs(gpd_shape) < 1e-6) {
  
  predicted_excess <- -gpd_scale *
    log(1 - probabilities)
  
} else {
  
  predicted_excess <- (
    gpd_scale / gpd_shape
  ) * (
    (1 - probabilities)^(-gpd_shape) - 1
  )
}

# Convert predicted excesses back into full claim amounts
predicted_claims <- threshold + predicted_excess

# Calculate observed claim quantiles among claims above threshold
observed_claims <- as.numeric(
  quantile(large_claims, probabilities)
)

# Create comparison table
gpd_comparison <- data.frame(
  Percentile = paste0(probabilities * 100, "%"),
  Observed_Claim = observed_claims,
  GPD_Predicted_Claim = predicted_claims,
  Error_Percent = (
    predicted_claims - observed_claims
  ) / observed_claims * 100
)

print(gpd_comparison)

# Points near the diagonal indicate closer predictions.
# Points above the diagonal indicate overprediction.
# Points below the diagonal indicate underprediction.

plot(
  observed_claims,
  predicted_claims,
  log = "xy",
  main = "GPD: Observed vs Predicted Extreme Claims",
  xlab = "Observed Claim Amount",
  ylab = "GPD Predicted Claim Amount",
  pch = 19
)

abline(
  a = 0,
  b = 1,
  lty = 2
)

plot(
  sort(excesses),
  (1:length(excesses)) / length(excesses),
  main = "GPD: Empirical vs Fitted CDF",
  xlab = "Claim Excess Above Threshold",
  ylab = "Cumulative Probability",
  pch = 16,
  cex = 0.5
)

# Calculate fitted GPD CDF
sorted_excesses <- sort(excesses)

if (abs(gpd_shape) < 1e-6) {
  
  fitted_cdf <- 1 - exp(
    -sorted_excesses / gpd_scale
  )
  
} else {
  
  fitted_cdf <- 1 - (
    1 + gpd_shape * sorted_excesses / gpd_scale
  )^(-1 / gpd_shape)
}

lines(
  sorted_excesses,
  fitted_cdf,
  lwd = 2
)

# Save percentile comparison.
write.csv(
  gpd_comparison,
  "outputs/day11_gpd_quantile_comparison.csv",
  row.names = FALSE
)

# Save parameter estimates.
gpd_parameters <- data.frame(
  Parameter = c("Threshold", "Shape", "Scale"),
  Estimate = c(threshold, gpd_shape, gpd_scale)
)

write.csv(
  gpd_parameters,
  "outputs/day11_gpd_parameters.csv",
  row.names = FALSE
)

cat("Results saved in the outputs folder.\n")