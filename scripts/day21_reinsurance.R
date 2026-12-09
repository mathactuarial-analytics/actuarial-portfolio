freMTPL2sev <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claims <- freMTPL2sev$ClaimAmount

cat("Number of claims:", length(claims), "\n")
cat("Total claim cost:", sum(claims), "\n")
cat("Largest claim:", max(claims), "\n\n")

# Define different insurer retention levels
retention_levels <- c(10000, 25000, 50000, 100000, 250000)

# Create an empty results table
unlimited_results <- data.frame()

# Calculate reinsurance recoveries at each retention level
for (retention in retention_levels) {
  
  recovery <- pmax(claims - retention, 0)
  
  retained <- claims - recovery
  
  result <- data.frame(
    Retention = retention,
    Number_of_Claims = length(claims),
    Claims_With_Recovery = sum(recovery > 0),
    Total_Claim_Cost = sum(claims),
    Total_Insurer_Retained = sum(retained),
    Total_Reinsurance_Recovery = sum(recovery),
    Percentage_Transferred = sum(recovery) / sum(claims) * 100,
    Average_Recovery = mean(recovery),
    Maximum_Recovery = max(recovery)
  )
  
  unlimited_results <- rbind(unlimited_results, result)
}

# Display unlimited reinsurance results
cat("UNLIMITED EXCESS-OF-LOSS RESULTS\n")
print(unlimited_results)

# Set the retention and maximum reinsurance coverage
finite_retention <- 50000
coverage_limit <- 450000

# Calculate the reinsurer's payment within the coverage
finite_recovery <- pmin(
  pmax(claims - finite_retention, 0),
  coverage_limit
)

finite_retained <- claims - finite_recovery

finite_results <- data.frame(
  Retention = finite_retention,
  Coverage_Limit = coverage_limit,
  Number_of_Claims = length(claims),
  Claims_With_Recovery = sum(finite_recovery > 0),
  Total_Claim_Cost = sum(claims),
  Total_Insurer_Retained = sum(finite_retained),
  Total_Reinsurance_Recovery = sum(finite_recovery),
  Percentage_Transferred = sum(finite_recovery) / sum(claims) * 100,
  Maximum_Recovery = max(finite_recovery),
  Claims_Exceeding_Layer = sum(claims > finite_retention + coverage_limit)
)

cat("\nFINITE EXCESS-OF-LOSS RESULTS\n")
print(finite_results)

# Create a table showing the result for every individual claim
claim_level_results <- data.frame(
  Policy_ID = freMTPL2sev$IDpol,
  Claim_Amount = claims,
  Insurer_Retained = finite_retained,
  Reinsurance_Recovery = finite_recovery
)

# Export to CSV
write.csv(
  unlimited_results,
  "outputs/day21_unlimited_reinsurance.csv",
  row.names = FALSE
)

write.csv(
  finite_results,
  "outputs/day21_finite_reinsurance.csv",
  row.names = FALSE
)

write.csv(
  claim_level_results,
  "outputs/day21_claim_level_reinsurance.csv",
  row.names = FALSE
)