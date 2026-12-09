# Purpose
# Compare two probability distributions used to model
# insurance claim severity
#
# Models:
# 1. Lognormal
# 2. Gamma

# No removing or changing any claims

file_path <- list.files(
  path = ".",
  pattern = "^freMTPL2sev\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(file_path) == 0) {
  stop("CSV file not found. Check the Files pane.")
}

claims <- read.csv(file_path[1])

claim_amount <- claims$ClaimAmount[
  !is.na(claims$ClaimAmount) &
    is.finite(claims$ClaimAmount) &
    claims$ClaimAmount > 0
]

cat("Number of usable claims:", length(claim_amount), "\n")

log_claim_amount <- log(claim_amount)

# Estimate the mean of log claim amounts
lognormal_meanlog <- mean(log_claim_amount)

# Estimate the standard deviation of log claim amounts
lognormal_sdlog <- sqrt(
  mean((log_claim_amount - lognormal_meanlog)^2)
)

# digamma() is the mathematical digamma function.
# uniroot() finds the value that solves the likelihood equation.

gamma_mean <- mean(claim_amount)

gamma_log_mean <- mean(log(claim_amount))

gamma_shape <- uniroot(
  function(shape) {
    log(shape) - digamma(shape) -
      log(gamma_mean) + gamma_log_mean
  },
  interval = c(0.01, 100)
)$root

# Calculate the Gamma rate parameter.
gamma_rate <- gamma_shape / gamma_mean

cat("\n------------------------------\n")
cat("LOGNORMAL MODEL PARAMETERS\n")
cat("------------------------------\n")

cat("Meanlog:", lognormal_meanlog, "\n")
cat("Sdlog:", lognormal_sdlog, "\n")

cat("\n------------------------------\n")
cat("GAMMA MODEL PARAMETERS\n")
cat("------------------------------\n")

cat("Shape:", gamma_shape, "\n")
cat("Rate:", gamma_rate, "\n")

probabilities <- c(
  0.50,
  0.75,
  0.90,
  0.95,
  0.99,
  0.995,
  0.999
)

# Calculate actual claim percentiles
observed <- as.numeric(
  quantile(claim_amount, probabilities)
)

# Calculate the predicted percentiles from the Lognormal model.
lognormal_predicted <- qlnorm(
  probabilities,
  meanlog = lognormal_meanlog,
  sdlog = lognormal_sdlog
)

# Calculate the predicted percentiles from the Gamma model
gamma_predicted <- qgamma(
  probabilities,
  shape = gamma_shape,
  rate = gamma_rate
)

# Combine actual and predicted values into one table

model_comparison <- data.frame(
  Percentile = paste0(probabilities * 100, "%"),
  Observed = observed,
  Lognormal = lognormal_predicted,
  Gamma = gamma_predicted
)

cat("\n------------------------------\n")
cat("OBSERVED VS PREDICTED CLAIM AMOUNTS\n")
cat("------------------------------\n")

print(model_comparison, row.names = FALSE)

# Formula:
# (Predicted - Observed) / Observed * 100
#
# Positive error = overprediction.
# Negative error = underprediction.
# Zero error = exact prediction.

model_comparison$Lognormal_Error_Percent <-
  100 * (
    model_comparison$Lognormal -
      model_comparison$Observed
  ) / model_comparison$Observed

model_comparison$Gamma_Error_Percent <-
  100 * (
    model_comparison$Gamma -
      model_comparison$Observed
  ) / model_comparison$Observed

cat("\n------------------------------\n")
cat("PERCENTAGE PREDICTION ERRORS\n")
cat("------------------------------\n")

print(
  model_comparison[
    ,
    c(
      "Percentile",
      "Lognormal_Error_Percent",
      "Gamma_Error_Percent"
    )
  ],
  row.names = FALSE
)

# Plot observed claim percentiles on the horizontal axis.
# Plot predicted claim percentiles on the vertical axis.
#
# Logarithmic scales make it easier to compare
# ordinary claims and extremely large claims.
#
# Points closer to the red line represent better predictions.

plot(
  observed,
  lognormal_predicted,
  log = "xy",
  pch = 19,
  xlab = "Observed claim percentiles",
  ylab = "Predicted claim percentiles",
  main = "Observed vs Predicted: Lognormal and Gamma"
)

# Add Gamma model predictions
points(
  observed,
  gamma_predicted,
  pch = 17
)

# Add perfect prediction reference line
abline(
  a = 0,
  b = 1,
  col = "red",
  lwd = 2
)

# Add legend
legend(
  "topleft",
  legend = c(
    "Lognormal",
    "Gamma",
    "Perfect prediction"
  ),
  pch = c(19, 17, NA),
  lty = c(NA, NA, 1),
  col = c("black", "black", "red"),
  bty = "n"
)

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

write.csv(
  model_comparison,
  "outputs/day09_distribution_prediction_comparison.csv",
  row.names = FALSE
)

cat("\nResults saved successfully.\n")

cat(
  "File: outputs/day09_distribution_prediction_comparison.csv\n"
)

