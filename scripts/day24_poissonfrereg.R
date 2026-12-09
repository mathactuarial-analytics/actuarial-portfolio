set.seed(123)

# Select a random sample of 100,000 policies
sample_rows <- sample(
  nrow(freMTPL2freq),
  100000
)

frequency_sample <- freMTPL2freq[sample_rows, ]

frequency_sample$VehBrand <- as.factor(frequency_sample$VehBrand)
frequency_sample$VehGas <- as.factor(frequency_sample$VehGas)
frequency_sample$Area <- as.factor(frequency_sample$Area)

# Fit a simplified Poisson frequency model
poisson_model <- glm(
  ClaimNb ~ DrivAge + BonusMalus + VehAge + Area +
    offset(log(Exposure)),
  data = frequency_sample,
  family = poisson(link = "log")
)

summary(poisson_model)

# Check for overdispersion in the Poisson model

pearson_dispersion <- sum(
  residuals(poisson_model, type = "pearson")^2
) / poisson_model$df.residual

print(pearson_dispersion)

# The Pearson dispersion statistic is approximately 2.69.
# This is substantially greater than 1.

# The conditional variance of claim counts appears greater
# than the Poisson model assumes.

# This suggests that a Negative Binomial regression model
# may provide a more appropriate representation of the data.