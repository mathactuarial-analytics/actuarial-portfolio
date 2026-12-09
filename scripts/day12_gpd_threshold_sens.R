claims <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claim_amount <- claims$ClaimAmount[
  is.finite(claims$ClaimAmount) &
    claims$ClaimAmount > 0
]

cat("Total usable claims:", length(claim_amount), "\n")

# Test four different percentile thresholds
threshold_percentiles <- c(
  0.90, 0.95, 0.975, 0.99
)

# Calculate the actual claim amount at each threshold
thresholds <- as.numeric(
  quantile(claim_amount, threshold_percentiles)
)

threshold_table <- data.frame(
  Percentile = c("90%", "95%", "97.5%", "99%"),
  Threshold = thresholds
)

print(threshold_table)

# xi = shape parameter
# beta = scale parameter
#
# We estimate log(beta) instead of beta directly
# This guarantees that beta remains positive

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
  
  # Check whether observations are inside the GPD
  support <- 1 + xi * data / beta
  
  if (any(support <= 0) || any(!is.finite(support))) {
    return(1e100)
  }
  
  # Calculate the negative log-likelihood
  log_likelihood <- -n * log(beta) -
    (1 / xi + 1) * sum(log(support))
  
  return(-log_likelihood)
}

# This function will fit a separate GPD model
# for each selected threshold

fit_gpd <- function(excess_data) {
  
  starting_shapes <- c(-0.2, 0.1, 0.5, 0.9)
  
  fitted_models <- lapply(
    starting_shapes,
    function(start_shape) {
      
      # Estimate a reasonable starting scale value
      start_scale <- mean(excess_data) *
        (1 - start_shape)
      
      # Keep the starting scale positive
      start_scale <- max(start_scale, 0.001)
      
      optim(
        par = c(start_shape, log(start_scale)),
        fn = gpd_negative_loglik,
        data = excess_data,
        method = "L-BFGS-B",
        lower = c(-0.49, log(0.001)),
        upper = c(2, log(10000000))
      )
    }
  )
  
  # Keep models that converged successfully
  successful_models <- Filter(
    function(model) {
      model$convergence == 0 &&
        is.finite(model$value)
    },
    fitted_models
  )
  
  if (length(successful_models) == 0) {
    return(NULL)
  }
  
  best_model <- successful_models[[
    which.min(
      vapply(
        successful_models,
        function(model) model$value,
        numeric(1)
      )
    )
  ]]
  
  return(best_model)
}

# Create an empty results table
results <- data.frame()

for (i in seq_along(thresholds)) {
  
  # Select current threshold
  current_threshold <- thresholds[i]
  
  # Identify claims strictly above threshold
  large_claims <- claim_amount[
    claim_amount > current_threshold
  ]
  
  # Calculate excess amounts
  excesses <- large_claims - current_threshold
  
  # Fit the GPD to these excess amounts
  model <- fit_gpd(excesses)
  
  # Handle unsuccessful fits
  if (is.null(model)) {
    
    cat(
      "WARNING: No successful fit at threshold",
      current_threshold, "\n"
    )
    
    next
  }
  
  # Extract estimated parameters
  shape <- model$par[1]
  scale <- exp(model$par[2])
  
  # Store results
  results <- rbind(
    results,
    data.frame(
      Percentile = c("90%", "95%", "97.5%", "99%")[i],
      Threshold = current_threshold,
      NumberOfClaims = length(excesses),
      MeanExcess = mean(excesses),
      Shape = shape,
      Scale = scale,
      NegativeLogLikelihood = model$value,
      Convergence = model$convergence
    )
  )
}

cat("\nGPD THRESHOLD SENSITIVITY RESULTS\n")
cat("------------------------------------\n")

print(results)

plot(
  results$Threshold,
  results$Shape,
  type = "b",
  pch = 19,
  main = "GPD Shape Parameter vs Threshold",
  xlab = "Claim Amount Threshold",
  ylab = "Estimated Shape Parameter"
)

# Add a horizontal reference line at zero
abline(
  h = 0,
  lty = 2
)

plot(
  results$Threshold,
  results$Scale,
  type = "b",
  pch = 19,
  main = "GPD Scale Parameter vs Threshold",
  xlab = "Claim Amount Threshold",
  ylab = "Estimated Scale Parameter"
)

# Higher thresholds leave fewer observations
# available for estimating the GPD.

plot(
  results$Threshold,
  results$NumberOfClaims,
  type = "b",
  pch = 19,
  main = "Number of Claims Above Each Threshold",
  xlab = "Claim Amount Threshold",
  ylab = "Number of Excess Claims"
)

dir.create(
  "outputs",
  showWarnings = FALSE
)

write.csv(
  results,
  "outputs/day12_gpd_threshold_sensitivity.csv",
  row.names = FALSE
)

cat("\nDay 12 completed.\n")

# Implication:
# Threshold selection affects the estimated tail behaviour
# and should be supported by statistical diagnostics
# rather than chosen arbitrarily
