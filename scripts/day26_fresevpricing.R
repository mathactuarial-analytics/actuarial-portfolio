library(MASS)

# Load the frequency dataset
freMTPL2freq <- read.csv(
  "Actuarial Portfolio/data/freMTPL2freq.csv",
  stringsAsFactors = FALSE
)

# Load the severity dataset
freMTPL2sev <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

set.seed(123)

sample_rows <- sample(
  nrow(freMTPL2freq),
  100000
)

frequency_sample <- freMTPL2freq[sample_rows, ]

# Convert Area into a factor
frequency_sample$Area <- as.factor(
  frequency_sample$Area
)

poisson_model <- glm(
  ClaimNb ~ DrivAge + BonusMalus + VehAge + Area +
    offset(log(Exposure)),
  data = frequency_sample,
  family = poisson(link = "log")
)

negative_binomial_model <- glm.nb(
  ClaimNb ~ DrivAge + BonusMalus + VehAge + Area +
    offset(log(Exposure)),
  data = frequency_sample,
  link = log
)

# Observed annual claim frequency
observed_frequency <- sum(
  frequency_sample$ClaimNb
) / sum(frequency_sample$Exposure)

# Predicted annual frequency from Poisson
poisson_predicted_claims <- predict(
  poisson_model,
  type = "response"
)

poisson_frequency <- sum(
  poisson_predicted_claims
) / sum(frequency_sample$Exposure)

# Predicted annual frequency from Negative Binomial
nb_predicted_claims <- predict(
  negative_binomial_model,
  type = "response"
)

nb_frequency <- sum(
  nb_predicted_claims
) / sum(frequency_sample$Exposure)

frequency_comparison <- data.frame(
  Model = c(
    "Observed",
    "Poisson",
    "Negative Binomial"
  ),
  Annual_Claim_Frequency = c(
    observed_frequency,
    poisson_frequency,
    nb_frequency
  )
)

print(frequency_comparison)

claim_amounts <- freMTPL2sev$ClaimAmount

# Empirical average claim severity
empirical_severity <- mean(claim_amounts)

# Fit a Lognormal distribution to claim severity
log_claims <- log(claim_amounts)

lognormal_meanlog <- mean(log_claims)

lognormal_sdlog <- sqrt(
  mean((log_claims - lognormal_meanlog)^2)
)

# Expected severity under Lognormal model
lognormal_severity <- exp(
  lognormal_meanlog + (lognormal_sdlog^2 / 2)
)

# Severity estimates
severity_comparison <- data.frame(
  Severity_Method = c(
    "Empirical Average",
    "Lognormal Model"
  ),
  Expected_Severity = c(
    empirical_severity,
    lognormal_severity
  )
)

print(severity_comparison)

# Four pure premium scenarios
pure_premium_comparison <- data.frame(
  Scenario = c(
    "Poisson + Empirical Severity",
    "Poisson + Lognormal Severity",
    "Negative Binomial + Empirical Severity",
    "Negative Binomial + Lognormal Severity"
  ),
  Frequency_Model = c(
    "Poisson",
    "Poisson",
    "Negative Binomial",
    "Negative Binomial"
  ),
  Severity_Method = c(
    "Empirical Average",
    "Lognormal Model",
    "Empirical Average",
    "Lognormal Model"
  ),
  Expected_Frequency = c(
    poisson_frequency,
    poisson_frequency,
    nb_frequency,
    nb_frequency
  ),
  Expected_Severity = c(
    empirical_severity,
    lognormal_severity,
    empirical_severity,
    lognormal_severity
  )
)

pure_premium_comparison$Pure_Premium <-
  pure_premium_comparison$Expected_Frequency *
  pure_premium_comparison$Expected_Severity

# Pure premium comparison
print(pure_premium_comparison)

# Percentage difference between the scenarios
pure_premium_comparison$Difference_From_First_Percent <-
  (
    pure_premium_comparison$Pure_Premium /
      pure_premium_comparison$Pure_Premium[1] - 1
  ) * 100

print(pure_premium_comparison)

dir.create("outputs", showWarnings = FALSE)

write.csv(
  frequency_comparison,
  "outputs/day26_frequency_comparison.csv",
  row.names = FALSE
)

write.csv(
  severity_comparison,
  "outputs/day26_severity_comparison.csv",
  row.names = FALSE
)

write.csv(
  pure_premium_comparison,
  "outputs/day26_pure_premium_comparison.csv",
  row.names = FALSE
)

model_parameters <- data.frame(
  Parameter = c(
    "Lognormal meanlog",
    "Lognormal sdlog",
    "Negative Binomial theta",
    "Poisson AIC",
    "Negative Binomial AIC"
  ),
  Value = c(
    lognormal_meanlog,
    lognormal_sdlog,
    negative_binomial_model$theta,
    AIC(poisson_model),
    AIC(negative_binomial_model)
  )
)

write.csv(
  model_parameters,
  "outputs/day26_model_parameters.csv",
  row.names = FALSE
)

print(model_parameters)

# The frequency models use a random sample of 100,000
# policies from the French motor insurance frequency dataset.

# The Poisson and Negative Binomial models provide
# alternative estimates of annual claim frequency.

# The observed annual claim frequency in the sampled
# frequency dataset was approximately 0.1018 claims
# per policy-year.

# The Poisson model reproduced the observed aggregate
# frequency because it was fitted to the same sample
# with an intercept.

# The Negative Binomial model estimated a frequency
# of approximately 0.1031 claims per policy-year.

# The empirical average claim severity was approximately
# 2,278.54 monetary units.

# The fitted Lognormal model estimated expected severity
# of approximately 1,792.36 monetary units.

# The Lognormal estimate was approximately 21.34%
# below the empirical average severity.

# The highest pure premium was approximately
# 234.83 using Negative Binomial frequency and empirical
# average severity.

# The lowest pure premium was approximately
# 182.49 using Poisson frequency and Lognormal severity.

# The frequency and severity datasets are not linked
# policy by policy. 