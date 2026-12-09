file_path <- list.files(
  path = ".",
  pattern = "^freMTPL2sev\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(file_path) == 0) {
  stop("CSV file not found. Check the project Files pane.")
}

freMTPL2sev <- read.csv(file_path[1])

stopifnot(all(c("IDpol", "ClaimAmount") %in% names(freMTPL2sev)))

claim_amount <- freMTPL2sev$ClaimAmount[
  !is.na(freMTPL2sev$ClaimAmount) &
    is.finite(freMTPL2sev$ClaimAmount) &
    freMTPL2sev$ClaimAmount > 0
]

length(claim_amount)

# Number of usable claim records
number_of_claims <- length(claim_amount)

# Total cost of all claims
total_claim_cost <- sum(claim_amount)

# Average claim amount
mean_severity <- mean(claim_amount)

# Middle claim amount
median_severity <- median(claim_amount)

# Measure spread out claim amounts
severity_sd <- sd(claim_amount)

# Calculate percentiles
severity_percentiles <- quantile(
  claim_amount,
  probs = c(0.50, 0.75, 0.90, 0.95, 0.99)
)

cat("Number of claims:", number_of_claims, "\n")
cat("Total claim cost:", round(total_claim_cost, 2), "\n")
cat("Mean claim severity:", round(mean_severity, 2), "\n")
cat("Median claim severity:", round(median_severity, 2), "\n")
cat("Standard deviation:", round(severity_sd, 2), "\n")

print(round(severity_percentiles, 2))

severity_summary <- data.frame(
  Metric = c(
    "Number of Claims",
    "Total Claim Cost",
    "Mean Severity",
    "Median Severity",
    "Standard Deviation",
    "75th Percentile",
    "90th Percentile",
    "95th Percentile",
    "99th Percentile"
  ),
  
  Value = c(
    number_of_claims,
    total_claim_cost,
    mean_severity,
    median_severity,
    severity_sd,
    severity_percentiles[2],
    severity_percentiles[3],
    severity_percentiles[4],
    severity_percentiles[5]
  )
)

# Round to two decimal places
severity_summary$Value <- round(severity_summary$Value, 2)

print(severity_summary, row.names = FALSE)

# Create an outputs folder 
if (!dir.exists("outputs")) {
  dir.create("outputs")
}

write.csv(
  severity_summary,
  "outputs/day05_severity_summary.csv",
  row.names = FALSE
)

file.exists("outputs/day05_severity_summary.csv")