claims <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claim_amount <- claims$ClaimAmount[
  is.finite(claims$ClaimAmount) &
    claims$ClaimAmount > 0
]

cat("Total usable claims:", length(claim_amount), "\n")

threshold <- as.numeric(
  quantile(claim_amount, 0.95)
)

large_claims <- claim_amount[
  claim_amount > threshold
]

excesses <- large_claims - threshold

cat("Threshold:", threshold, "\n")
cat("Number of excess claims:", length(excesses), "\n")

gpd_negative_loglik <- function(parameters, data) {
  
  xi <- parameters[1]
  beta <- exp(parameters[2])
  
  if (!is.finite(beta) || beta <= 0) {
    return(1e100)
  }
  
  n <- length(data)
  
  if (abs(xi) < 1e-6) {
    return(
      n * log(beta) + sum(data) / beta
    )
  }
  
  support <- 1 + xi * data / beta
  
  if (any(support <= 0) || any(!is.finite(support))) {
    return(1e100)
  }
  
  log_likelihood <- -n * log(beta) -
    (1 / xi + 1) * sum(log(support))
  
  return(-log_likelihood)
}

starting_values <- c(
  0.9155,
  log(3441.923)
)

gpd_fit <- optim(
  par = starting_values,
  fn = gpd_negative_loglik,
  data = excesses,
  method = "L-BFGS-B",
  lower = c(-0.49, log(0.001)),
  upper = c(2, log(10000000))
)

# Extract fitted parameters
gpd_shape <- gpd_fit$par[1]
gpd_scale <- exp(gpd_fit$par[2])

cat("\nGPD PARAMETER ESTIMATES\n")
cat("Shape:", gpd_shape, "\n")
cat("Scale:", gpd_scale, "\n")
cat("Convergence:", gpd_fit$convergence, "\n")

gpd_quantile <- function(probability, shape, scale) {
  
  if (abs(shape) < 1e-6) {
    
    return(
      -scale * log(1 - probability)
    )
    
  } else {
    
    return(
      (scale / shape) *
        ((1 - probability)^(-shape) - 1)
    )
  }
}

probabilities <- ppoints(length(excesses))

observed_excess <- sort(excesses)

predicted_excess <- gpd_quantile(
  probabilities,
  gpd_shape,
  gpd_scale
)

plot(
  predicted_excess,
  observed_excess,
  main = "GPD Q-Q Plot",
  xlab = "Theoretical GPD Excess Quantiles",
  ylab = "Observed Excess Quantiles",
  pch = 16,
  cex = 0.5
)

abline(
  a = 0,
  b = 1,
  lty = 2
)

sorted_excesses <- sort(excesses)

empirical_probability <- (
  1:length(sorted_excesses)
) / (
  length(sorted_excesses) + 1
)

if (abs(gpd_shape) < 1e-6) {
  
  fitted_probability <- 1 -
    exp(-sorted_excesses / gpd_scale)
  
} else {
  
  fitted_probability <- 1 -
    (
      1 + gpd_shape * sorted_excesses / gpd_scale
    )^(-1 / gpd_shape)
}

plot(
  fitted_probability,
  empirical_probability,
  main = "GPD Probability Plot",
  xlab = "Fitted Cumulative Probability",
  ylab = "Empirical Cumulative Probability",
  pch = 16,
  cex = 0.5
)

# Perfect agreement would follow the diagonal
abline(
  a = 0,
  b = 1,
  lty = 2
)

return_period <- c(
  2, 5, 10, 20, 50, 100, 200, 500, 1000
)

# Convert return periods into conditional probabilities
return_probability <- 1 - 1 / return_period

# Calculate theoretical excess quantiles
return_excess <- gpd_quantile(
  return_probability,
  gpd_shape,
  gpd_scale
)

# Convert excess amounts into full claim amounts
return_claim <- threshold + return_excess

return_table <- data.frame(
  ReturnPeriod = return_period,
  ConditionalExceedanceProbability = 1 / return_period,
  PredictedExcess = return_excess,
  PredictedClaimAmount = return_claim
)

cat("\nRETURN-LEVEL RESULTS\n")
print(return_table)

plot(
  return_period,
  return_claim,
  type = "b",
  log = "xy",
  pch = 19,
  main = "GPD Return-Level Plot",
  xlab = "Conditional Return Period",
  ylab = "Predicted Claim Amount"
)

# Select the 20 largest excess observations
largest_excesses <- sort(
  excesses,
  decreasing = TRUE
)[1:20]

# Calculate their fitted cumulative probabilities
if (abs(gpd_shape) < 1e-6) {
  
  largest_fitted_cdf <- 1 -
    exp(-largest_excesses / gpd_scale)
  
} else {
  
  largest_fitted_cdf <- 1 -
    (
      1 + gpd_shape * largest_excesses / gpd_scale
    )^(-1 / gpd_shape)
}

largest_tail_probability <- 1 - largest_fitted_cdf

largest_claim_table <- data.frame(
  ObservedExcess = largest_excesses,
  ObservedClaimAmount = largest_excesses + threshold,
  FittedTailProbability = largest_tail_probability
)

cat("\n20 LARGEST EXCESS CLAIMS\n")
print(largest_claim_table)

dir.create(
  "outputs",
  showWarnings = FALSE
)

write.csv(
  return_table,
  "outputs/day13_gpd_return_levels.csv",
  row.names = FALSE
)

write.csv(
  largest_claim_table,
  "outputs/day13_gpd_largest_claims.csv",
  row.names = FALSE
)

# A Generalized Pareto Distribution (GPD) was fitted to
# claim excesses above the 95th-percentile threshold

# The estimated shape parameter was approximately 0.9155,
# and the scale parameter was approximately 3441.94.
# The optimization algorithm converged successfully

# The Q-Q plot generally followed the diagonal reference
# line, suggesting a reasonable fit across much of the
# distribution. However, a downward deviation
# appeared near the upper end, indicating potential
# overestimation of the most extreme quantiles

# The probability plot also remained reasonably close
# to the ascending diagonal reference line, providing
# additional support for the overall model fit

# The conditional return level estimates increased
# substantially for longer return periods. However,
# the longest return periods involve considerable
# extrapolation beyond the observed data

# These return periods are conditional on a claim already
# exceeding the 95th percentile threshold. They should
# not be interpreted as annual return periods

# Overall, the GPD appears to be a promising candidate
# for modelling extreme claim severity. Nevertheless,
# its most extreme predictions should be interpreted
# cautiously, and further validation is required.

# Implication:
# Extreme claims can have a disproportionate effect on
# insurance costs. Modelling the upper tail separately
# can support large loss assessment, reinsurance analysis,
# and risk management
