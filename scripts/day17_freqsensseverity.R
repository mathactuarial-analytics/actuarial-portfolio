freMTPL2sev <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claims <- freMTPL2sev$ClaimAmount

average_severity <- mean(claims)

print(average_severity)

frequency_scenarios <- c(0.05, 0.10, 0.15, 0.20)

# Examine unchanged severity and increases of 10%, 20%, 30%

severity_changes <- c(0, 0.10, 0.20, 0.30)

# Calculate adjusted severity values
adjusted_severities <- average_severity *
  (1 + severity_changes)

# Create every combination of frequency and severity
sensitivity_results <- expand.grid(
  ClaimFrequency = frequency_scenarios,
  SeverityIncrease = severity_changes
)

# Calculate adjusted severity for each scenario
sensitivity_results$AdjustedSeverity <-
  average_severity *
  (1 + sensitivity_results$SeverityIncrease)

sensitivity_results$ExpectedLoss <-
  sensitivity_results$ClaimFrequency *
  sensitivity_results$AdjustedSeverity

# Baseline frequency of 0.10

baseline_expected_loss <- 0.10 * average_severity

sensitivity_results$PercentageChange <-
  (sensitivity_results$ExpectedLoss /
     baseline_expected_loss - 1) * 100

print(sensitivity_results)

sensitivity_table <- with(
  sensitivity_results,
  tapply(
    ExpectedLoss,
    list(ClaimFrequency, SeverityIncrease),
    identity
  )
)

print(sensitivity_table)

write.csv(
  sensitivity_results,
  "outputs/day17_frequency_severity_sensitivity.csv",
  row.names = FALSE
)

# A baseline hypothetical claim frequency of 10% produced
# an expected loss of approximately 227.85 per exposure unit

# The sensitivity analysis demonstrated that expected losses
# increase proportionally with claim frequency and severity

# Increasing claim frequency from 10% to 20%, while holding
# severity constant, doubled expected losses

# Increasing severity by 30%, while holding frequency at
# 10%, increased expected losses by 30%

# When both frequency and severity increased, their effects
# compounded. A 20% frequency combined with a 30% severity
# increase produced an expected loss 160% above baseline

# These results demonstrate why insurers must monitor both
# claim frequency and claim severity when assessing expected
# claims costs and developing pricing assumptions