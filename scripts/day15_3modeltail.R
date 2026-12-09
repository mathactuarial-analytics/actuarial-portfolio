claims_data <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claims <- claims_data$ClaimAmount

claims <- claims[
  is.finite(claims) & claims > 0
]

log_claims <- log(claims)

lognormal_meanlog <- mean(log_claims)
lognormal_sdlog <- sqrt(mean(
  (log_claims - lognormal_meanlog)^2
))

gamma_equation <- function(shape) {
  
  log(shape) - digamma(shape) -
    (log(mean(claims)) - mean(log(claims)))
}

gamma_shape <- uniroot(
  gamma_equation,
  interval = c(0.000001, 1000000)
)$root

gamma_rate <- gamma_shape / mean(claims)

# 95th percentile as initial GPD threshold
threshold <- as.numeric(
  quantile(claims, 0.95)
)

excesses <- claims[claims > threshold] - threshold

exceedance_probability <- mean(claims > threshold)

# Define the negative log likelihood function
gpd_nll <- function(parameters, excesses) {
  
  shape <- parameters[1]
  scale <- exp(parameters[2])
  
    if (abs(shape) < 1e-6) {
    
    log_likelihood <- sum(
      -log(scale) - excesses / scale
    )
    
  } else {
    
    support <- 1 + shape * excesses / scale
    
    # Invalid parameter values receive a large penalty
    if (any(support <= 0)) {
      return(1e100)
    }
    
    log_likelihood <- sum(
      -log(scale) -
        (1 / shape + 1) * log(support)
    )
  }
  
  return(-log_likelihood)
}

starting_shapes <- c(-0.2, 0.1, 0.5, 0.9)

gpd_fits <- lapply(starting_shapes, function(start_shape) {
  
  optim(
    par = c(start_shape, log(mean(excesses))),
    fn = gpd_nll,
    excesses = excesses,
    method = "L-BFGS-B",
    lower = c(-0.49, log(1)),
    upper = c(2, log(max(excesses) * 100))
  )
})

valid_fits <- Filter(
  function(x) x$convergence == 0,
  gpd_fits
)

if (length(valid_fits) == 0) {
  stop("GPD optimization did not converge.")
}

best_fit <- valid_fits[[
  which.min(sapply(valid_fits, function(x) x$value))
]]

gpd_shape <- best_fit$par[1]
gpd_scale <- exp(best_fit$par[2])

percentiles <- c(
  0.95,
  0.975,
  0.99,
  0.995,
  0.999
)

# ACTUAL CLAIM AMOUNTS

observed_claims <- as.numeric(
  quantile(claims, percentiles)
)

# LOGNORMAL PREDICTIONS

lognormal_predictions <- qlnorm(
  percentiles,
  meanlog = lognormal_meanlog,
  sdlog = lognormal_sdlog
)

# GAMMA PREDICTIONS

gamma_predictions <- qgamma(
  percentiles,
  shape = gamma_shape,
  rate = gamma_rate
)

# Convert whole portfolio percentiles into conditional
# probabilities among claims exceeding the threshold
conditional_probabilities <- (
  1 - percentiles
) / exceedance_probability

if (abs(gpd_shape) < 1e-6) {
  
  gpd_excess_predictions <- -gpd_scale *
    log(conditional_probabilities)
  
} else {
  
  gpd_excess_predictions <- (
    gpd_scale / gpd_shape
  ) * (
    conditional_probabilities^(-gpd_shape) - 1
  )
}

gpd_predictions <- threshold +
  gpd_excess_predictions

comparison_table <- data.frame(
  Percentile = paste0(percentiles * 100, "%"),
  Observed = observed_claims,
  Lognormal = lognormal_predictions,
  Gamma = gamma_predictions,
  GPD = gpd_predictions
)

# Percentage Prediction Errors

comparison_table$LognormalErrorPercent <- (
  (comparison_table$Lognormal -
     comparison_table$Observed) /
    comparison_table$Observed
) * 100

comparison_table$GammaErrorPercent <- (
  (comparison_table$Gamma -
     comparison_table$Observed) /
    comparison_table$Observed
) * 100

comparison_table$GPDErrorPercent <- (
  (comparison_table$GPD -
     comparison_table$Observed) /
    comparison_table$Observed
) * 100

# Absolute Prediction Errors

comparison_table$LognormalAbsoluteError <- abs(
  comparison_table$LognormalErrorPercent
)

comparison_table$GammaAbsoluteError <- abs(
  comparison_table$GammaErrorPercent
)

comparison_table$GPDAbsoluteError <- abs(
  comparison_table$GPDErrorPercent
)

# IDENTIFY CLOSEST MODEL AT EACH PERCENTILE

comparison_table$BestFit <- apply(
  comparison_table[, c(
    "LognormalAbsoluteError",
    "GammaAbsoluteError",
    "GPDAbsoluteError"
  )],
  1,
  function(errors) {
    names(errors)[which.min(errors)]
  }
)

cat("\nMODEL PARAMETERS\n")

cat("\nLognormal meanlog:", lognormal_meanlog, "\n")
cat("Lognormal sdlog:", lognormal_sdlog, "\n")

cat("\nGamma shape:", gamma_shape, "\n")
cat("Gamma rate:", gamma_rate, "\n")

cat("\nGPD threshold:", threshold, "\n")
cat("GPD exceedances:", length(excesses), "\n")
cat("GPD shape:", gpd_shape, "\n")
cat("GPD scale:", gpd_scale, "\n")
cat("GPD convergence:", best_fit$convergence, "\n")

cat("\nTHREE-MODEL EXTREME TAIL COMPARISON\n")

print(comparison_table)

average_errors <- data.frame(
  Model = c("Lognormal", "Gamma", "GPD"),
  AverageAbsoluteError = c(
    mean(comparison_table$LognormalAbsoluteError),
    mean(comparison_table$GammaAbsoluteError),
    mean(comparison_table$GPDAbsoluteError)
  )
)

cat("\nAVERAGE ABSOLUTE PERCENTAGE ERROR\n")

print(average_errors)

plot(
  percentiles * 100,
  observed_claims,
  type = "b",
  pch = 19,
  log = "y",
  ylim = range(c(
    observed_claims,
    lognormal_predictions,
    gamma_predictions,
    gpd_predictions
  )),
  main = "Three-Model Extreme Claim Comparison",
  xlab = "Whole-Portfolio Percentile",
  ylab = "Claim Amount"
)

lines(
  percentiles * 100,
  lognormal_predictions,
  type = "b",
  pch = 17
)

lines(
  percentiles * 100,
  gamma_predictions,
  type = "b",
  pch = 15
)

lines(
  percentiles * 100,
  gpd_predictions,
  type = "b",
  pch = 18
)

legend(
  "topleft",
  legend = c(
    "Observed",
    "Lognormal",
    "Gamma",
    "GPD"
  ),
  pch = c(19, 17, 15, 18),
  lty = 1
)

write.csv(
  comparison_table,
  "outputs/day15_three_model_tail_comparison.csv",
  row.names = FALSE
)

write.csv(
  average_errors,
  "outputs/day15_average_model_errors.csv",
  row.names = FALSE
)

# The GPD produced the lowest absolute prediction error
# at all five percentiles

# The average absolute percentage errors were:
# GPD: 5.58%
# Lognormal: 36.46%
# Gamma: 49.90%

# The Lognormal and Gamma models
# underestimated the most extreme claim amounts.
# The actual claim amount
# was approximately 162,784 compared with predictions
# of 31,257 and 19,973

# The GPD predicted approximately 136,187 at the
# 99.9th percentile, producing a
# smaller prediction error