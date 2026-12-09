freMTPL2sev <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

# Set a seed so the results can be reproduced
set.seed(123)

policy_ids <- unique(freMTPL2sev$IDpol)

# Randomly select 80% of policies for training
train_policy_ids <- sample(
  policy_ids,
  size = floor(0.80 * length(policy_ids))
)

train_data <- freMTPL2sev[
  freMTPL2sev$IDpol %in% train_policy_ids,
]

test_data <- freMTPL2sev[
  !(freMTPL2sev$IDpol %in% train_policy_ids),
]

train_claims <- train_data$ClaimAmount
test_claims <- test_data$ClaimAmount

# Display split sizes
cat("Training claims:", length(train_claims), "\n")
cat("Testing claims:", length(test_claims), "\n")

cat(
  "Training policies:",
  length(unique(train_data$IDpol)),
  "\n"
)

cat(
  "Testing policies:",
  length(unique(test_data$IDpol)),
  "\n"
)

# Confirm that no policy appears in both groups
cat(
  "Policies appearing in both groups:",
  length(intersect(
    unique(train_data$IDpol),
    unique(test_data$IDpol)
  )),
  "\n"
)

lognormal_meanlog <- mean(log(train_claims))
lognormal_sdlog <- sd(log(train_claims))

cat("\nLognormal parameters:\n")
print(lognormal_meanlog)
print(lognormal_sdlog)

gamma_constant <- log(mean(train_claims)) -
  mean(log(train_claims))

gamma_shape <- uniroot(
  function(shape) {
    log(shape) - digamma(shape) - gamma_constant
  },
  interval = c(0.001, 100000)
)$root

gamma_rate <- gamma_shape / mean(train_claims)

cat("\nGamma parameters:\n")
print(gamma_shape)
print(gamma_rate)

gpd_threshold <- as.numeric(
  quantile(train_claims, 0.95)
)

train_excesses <- train_claims[
  train_claims > gpd_threshold
] - gpd_threshold

tail_probability <- mean(train_claims > gpd_threshold)

# Define the GPD negative log likelihood function
gpd_nll <- function(parameters) {
  
  shape <- parameters[1]
  scale <- exp(parameters[2])
  
  if (scale <= 0) {
    return(1e100)
  }
  
  support_values <- 1 +
    shape * train_excesses / scale
  
  if (any(support_values <= 0)) {
    return(1e100)
  }
  
  length(train_excesses) * log(scale) +
    (1 + 1 / shape) * sum(log(support_values))
}

gpd_fit <- optim(
  par = c(0.8, log(mean(train_excesses))),
  fn = gpd_nll,
  method = "L-BFGS-B",
  lower = c(0.001, log(0.000001)),
  upper = c(3, log(max(train_excesses) * 100))
)

gpd_shape <- gpd_fit$par[1]
gpd_scale <- exp(gpd_fit$par[2])

# Display fitted parameters
cat("\nGPD parameters:\n")
print(gpd_shape)
print(gpd_scale)

cat("GPD threshold:", gpd_threshold, "\n")
cat("Training exceedances:", length(train_excesses), "\n")
cat("Training tail probability:", tail_probability, "\n")
cat("GPD convergence code:", gpd_fit$convergence, "\n")

percentiles <- c(0.95, 0.975, 0.99, 0.995, 0.999)

observed_quantiles <- as.numeric(
  quantile(test_claims, percentiles)
)

lognormal_predictions <- qlnorm(
  percentiles,
  meanlog = lognormal_meanlog,
  sdlog = lognormal_sdlog
)

gamma_predictions <- qgamma(
  percentiles,
  shape = gamma_shape,
  rate = gamma_rate
)

gpd_conditional_probabilities <- 1 -
  (1 - percentiles) / tail_probability

gpd_conditional_probabilities <- pmax(
  0,
  pmin(1, gpd_conditional_probabilities)
)

gpd_predictions <- gpd_threshold +
  (gpd_scale / gpd_shape) *
  (
    (1 - gpd_conditional_probabilities)^(-gpd_shape) - 1
  )

validation_results <- data.frame(
  Percentile = percentiles * 100,
  Observed = observed_quantiles,
  Lognormal = lognormal_predictions,
  Gamma = gamma_predictions,
  GPD = gpd_predictions
)

# Percentage prediction errors
validation_results$LognormalError <-
  (
    validation_results$Lognormal /
      validation_results$Observed - 1
  ) * 100

validation_results$GammaError <-
  (
    validation_results$Gamma /
      validation_results$Observed - 1
  ) * 100

validation_results$GPDError <-
  (
    validation_results$GPD /
      validation_results$Observed - 1
  ) * 100

# Validation results
cat("\nOut-of-sample model comparison:\n")
print(validation_results)

average_errors <- data.frame(
  Model = c("Lognormal", "Gamma", "GPD"),
  
  AverageAbsolutePercentageError = c(
    mean(abs(validation_results$LognormalError)),
    mean(abs(validation_results$GammaError)),
    mean(abs(validation_results$GPDError))
  )
)

cat("\nAverage absolute percentage errors:\n")
print(average_errors)

write.csv(
  validation_results,
  "outputs/day18_out_of_sample_validation.csv",
  row.names = FALSE
)

write.csv(
  average_errors,
  "outputs/day18_model_error_comparison.csv",
  row.names = FALSE
)

# The GPD model was fitted to training claims exceeding
# the training dataset's 95th percentile threshold

# The GPD optimizer converged successfully, with a
# convergence code of zero

# The GPD model achieved an average absolute percentage
# error of approximately 9.40%

# Lognormal model achieved approximately 39.09%,
# Gamma model achieved approximately 53.78%

# The GPD model therefore provided the closest overall
# approximation of the testing dataset's selected
# severity percentiles

# At the 99.9th percentile, the actual testing value was
# approximately 184,974.53, compared with a GPD prediction
# of approximately 140,568.58

# GPD distribution may provide a more suitable representation of the extreme
# claim severity tail in this dataset