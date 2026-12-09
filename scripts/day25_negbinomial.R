freMTPL2freq <- read.csv(
  "Actuarial Portfolio/data/freMTPL2freq.csv",
  stringsAsFactors = FALSE
)

set.seed(123)

sample_rows <- sample(
  nrow(freMTPL2freq),
  100000
)

frequency_sample <- freMTPL2freq[sample_rows, ]

frequency_sample$VehBrand <- as.factor(frequency_sample$VehBrand)
frequency_sample$VehGas <- as.factor(frequency_sample$VehGas)
frequency_sample$Area <- as.factor(frequency_sample$Area)

poisson_model <- glm(
  ClaimNb ~ DrivAge + BonusMalus + VehAge + Area +
    offset(log(Exposure)),
  data = frequency_sample,
  family = poisson(link = "log")
)

summary(poisson_model)

# Poisson dispersion
poisson_dispersion <- sum(
  residuals(poisson_model, type = "pearson")^2
) / poisson_model$df.residual

print(poisson_dispersion)

library(MASS)

# Fit the Negative Binomial model
negative_binomial_model <- glm.nb(
  ClaimNb ~ DrivAge + BonusMalus + VehAge + Area +
    offset(log(Exposure)),
  data = frequency_sample,
  link = log
)

summary(negative_binomial_model)

# Negative Binomial dispersion
nb_dispersion <- sum(
  residuals(negative_binomial_model, type = "pearson")^2
) / negative_binomial_model$df.residual

print(nb_dispersion)

# Display the estimated Negative Binomial theta parameter
print(negative_binomial_model$theta)

model_comparison <- data.frame(
  Model = c("Poisson", "Negative Binomial"),
  AIC = c(
    AIC(poisson_model),
    AIC(negative_binomial_model)
  ),
  Pearson_Dispersion = c(
    poisson_dispersion,
    nb_dispersion
  )
)

print(model_comparison)

poisson_coefficients <- coef(summary(poisson_model))
nb_coefficients <- coef(summary(negative_binomial_model))

coefficient_comparison <- data.frame(
  Variable = rownames(poisson_coefficients),
  Poisson_Estimate = poisson_coefficients[, "Estimate"],
  Poisson_Frequency_Ratio = exp(
    poisson_coefficients[, "Estimate"]
  ),
  Poisson_P_Value = poisson_coefficients[, "Pr(>|z|)"],
  NB_Estimate = nb_coefficients[rownames(poisson_coefficients), "Estimate"],
  NB_Frequency_Ratio = exp(
    nb_coefficients[rownames(poisson_coefficients), "Estimate"]
  ),
  NB_P_Value = nb_coefficients[rownames(poisson_coefficients), "Pr(>|z|)"]
)

print(coefficient_comparison)

dir.create("outputs", showWarnings = FALSE)

write.csv(
  model_comparison,
  "outputs/day25_model_comparison.csv",
  row.names = FALSE
)

# Coefficient comparison
write.csv(
  coefficient_comparison,
  "outputs/day25_coefficient_comparison.csv",
  row.names = FALSE
)

model_summary <- data.frame(
  Model = c("Poisson", "Negative Binomial"),
  Observations = c(
    nobs(poisson_model),
    nobs(negative_binomial_model)
  ),
  AIC = c(
    AIC(poisson_model),
    AIC(negative_binomial_model)
  ),
  Residual_Deviance = c(
    deviance(poisson_model),
    deviance(negative_binomial_model)
  ),
  Pearson_Dispersion = c(
    poisson_dispersion,
    nb_dispersion
  )
)

write.csv(
  model_summary,
  "outputs/day25_model_summary.csv",
  row.names = FALSE
)

print(model_summary)

# The Poisson model serves as the baseline frequency model.
# The Negative Binomial model allows for additional variation
# beyond the Poisson variance assumption.

# The Poisson model previously produced a Pearson dispersion
# statistic of approximately 2.69, indicating overdispersion.

# The Negative Binomial model introduces a theta parameter
# that helps account for overdispersion.

# A lower AIC indicates a better balance of model fit and
# model complexity among the models being compared.

# The Negative Binomial model achieved a lower AIC than
# the Poisson model, suggesting improved model fit after
# accounting for additional model complexity.

# The Negative Binomial theta estimate was approximately
# 0.938 indicating meaningful extra variation beyond
# the Poisson variance assumption.

# The Pearson dispersion statistic decreased from
# approximately 2.69 to 2.60.

# The frequency ratio estimates were generally similar
# between the two models, suggesting that the estimated
# rating-factor relationships were relatively stable