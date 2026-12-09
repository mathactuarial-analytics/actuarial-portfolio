# Compare Lognormal and Generalized Pareto Distribution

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
lognormal_sdlog <- sd(log_claims)

# 95th percentile initial GPD threshold
threshold <- as.numeric(
  quantile(claims, 0.95)
)

excesses <- claims[claims > threshold] - threshold

exceedance_probability <- mean(claims > threshold)

gpd_nll <- function(parameters, excesses) {
  
  shape <- parameters[1]
  scale <- exp(parameters[2])
  
  if (abs(shape) < 1e-6) {
    
    log_likelihood <- sum(
      -log(scale) - excesses / scale
    )
    
  } else {
    
    support <- 1 + shape * excesses / scale
    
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

# Try several starting values to reduce dependence on
# the initial optimization values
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

observed_claims <- as.numeric(
  quantile(claims, percentiles)
)

lognormal_predictions <- qlnorm(
  percentiles,
  meanlog = lognormal_meanlog,
  sdlog = lognormal_sdlog
)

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
  GPD = gpd_predictions
)

# Prediction error
comparison_table$LognormalErrorPercent <- (
  (comparison_table$Lognormal -
     comparison_table$Observed) /
    comparison_table$Observed
) * 100

comparison_table$GPDErrorPercent <- (
  (comparison_table$GPD -
     comparison_table$Observed) /
    comparison_table$Observed
) * 100

# Absolute Error
comparison_table$LognormalAbsoluteError <- abs(
  comparison_table$LognormalErrorPercent
)

comparison_table$GPDAbsoluteError <- abs(
  comparison_table$GPDErrorPercent
)

# Results

cat("\nGPD MODEL PARAMETERS\n")

cat("Threshold:", threshold, "\n")
cat("Number of exceedances:", length(excesses), "\n")
cat("Shape:", gpd_shape, "\n")
cat("Scale:", gpd_scale, "\n")
cat("Convergence:", best_fit$convergence, "\n")

cat("\nEXTREME TAIL MODEL COMPARISON\n")

print(comparison_table)

plot(
  percentiles * 100,
  observed_claims,
  type = "b",
  pch = 19,
  log = "y",
  ylim = range(
    c(observed_claims,
      lognormal_predictions,
      gpd_predictions)
  ),
  main = "Extreme Claim: Model Prediction Comparison",
  xlab = "Whole Portfolio Percentile",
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
  gpd_predictions,
  type = "b",
  pch = 15
)

legend(
  "topleft",
  legend = c(
    "Observed",
    "Lognormal",
    "GPD"
  ),
  pch = c(19, 17, 15),
  lty = 1
)

write.csv(
  comparison_table,
  "outputs/day14_tail_model_comparison.csv",
  row.names = FALSE
)

