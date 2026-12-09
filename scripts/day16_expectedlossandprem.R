freMTPL2sev <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claims <- freMTPL2sev$ClaimAmount

number_of_claims <- length(claims)

total_claim_cost <- sum(claims)

average_severity <- mean(claims)

median_severity <- median(claims)

severity_summary <- data.frame(
  NumberOfClaims = number_of_claims,
  TotalClaimCost = total_claim_cost,
  AverageSeverity = average_severity,
  MedianSeverity = median_severity
)

print(severity_summary)

frequency_scenarios <- c(0.05, 0.10, 0.15, 0.20)

# Pure premium = Claim Frequency x Average Claim Severity

pure_premiums <- frequency_scenarios * average_severity

premium_comparison <- data.frame(
  ClaimFrequency = frequency_scenarios,
  AverageSeverity = average_severity,
  ExpectedLossPerExposure = pure_premiums
)

print(premium_comparison)

write.csv(
  severity_summary,
  "outputs/day16_severity_summary.csv",
  row.names = FALSE
)

write.csv(
  premium_comparison,
  "outputs/day16_pure_premium_scenarios.csv",
  row.names = FALSE
)

# The dataset contains 26,639 individual claims with a
# total claim cost of approximately 60,697,931.

# The average claim severity was 2,278.536, while the
# median claim severity was 1,172

# The current dataset allows us to calculate average
# claim severity but it does not contain exposure data
# needed to estimate actual claim frequency

# For example, increasing claim frequency from 0.05
# to 0.10 claims per exposure unit doubles the expected
# claim cost from approximately 113.93 to 227.85

# Implications:
# Accurate severity estimates contribute to more
# reliable expected loss calculations and pricing