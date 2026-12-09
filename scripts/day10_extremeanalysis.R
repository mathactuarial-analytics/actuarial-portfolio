# Investigate unusually large insurance claims.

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

# Keep valid positive claim amounts.
claim_amount <- claims$ClaimAmount[
  !is.na(claims$ClaimAmount) &
    is.finite(claims$ClaimAmount) &
    claims$ClaimAmount > 0
]

cat("Total usable claims:", length(claim_amount), "\n")

total_claim_cost <- sum(claim_amount)

# A threshold separates ordinary claims from claims
# Want to investigate as potentially extreme.
#
# Examine the 90th, 95th, 97.5th and 99th percentiles.

threshold_probabilities <- c(
  0.90,
  0.95,
  0.975,
  0.99
)

thresholds <- as.numeric(
  quantile(claim_amount, threshold_probabilities)
)

# Create an empty table to store results.
threshold_analysis <- data.frame(
  Percentile = paste0(
    threshold_probabilities * 100, "%"
  ),
  Threshold = thresholds,
  Claims_Above = integer(length(thresholds)),
  Percentage_Of_Claims = numeric(length(thresholds)),
  Average_Exceedance = numeric(length(thresholds)),
  Total_Exceedance_Cost = numeric(length(thresholds)),
  Percentage_Of_Total_Cost = numeric(length(thresholds))
)

# Calculate the statistics for each threshold.
for (i in seq_along(thresholds)) {
  
  # Select claims strictly greater than threshold.
  exceedances <- claim_amount[
    claim_amount > thresholds[i]
  ]
  
  # Calculate how many claims exceed threshold.
  threshold_analysis$Claims_Above[i] <- length(exceedances)
  
  # Calculate their percentage of all claims.
  threshold_analysis$Percentage_Of_Claims[i] <-
    100 * length(exceedances) / length(claim_amount)
  
  # Calculate average excess above threshold.
  threshold_analysis$Average_Exceedance[i] <-
    if (length(exceedances) > 0) {
      mean(exceedances - thresholds[i])
    } else {
      NA
    }
  
  # Calculate total cost of claims above threshold.
  threshold_analysis$Total_Exceedance_Cost[i] <-
    sum(exceedances)
  
  # Calculate their share of total claim cost.
  threshold_analysis$Percentage_Of_Total_Cost[i] <-
    100 * sum(exceedances) / total_claim_cost
}

cat("\nTHRESHOLD ANALYSIS\n")

print(
  threshold_analysis,
  row.names = FALSE
)

# We use the 95th percentile as an initial investigation point.

selected_threshold <- as.numeric(
  quantile(claim_amount, 0.95)
)

# Identify claims above threshold.
extreme_claims <- claim_amount[
  claim_amount > selected_threshold
]

cat("\nSELECTED INITIAL THRESHOLD\n")

cat("95th percentile:", selected_threshold, "\n")

cat(
  "Number of claims above threshold:",
  length(extreme_claims),
  "\n"
)

cat(
  "Average claim above threshold:",
  mean(extreme_claims),
  "\n"
)

cat(
  "Largest claim above threshold:",
  max(extreme_claims),
  "\n"
)

# Sort claim amounts from largest to smallest.
largest_claims <- sort(
  claim_amount,
  decreasing = TRUE
)

# Display the 20 largest claim records.
top_20_claims <- data.frame(
  Rank = 1:20,
  ClaimAmount = largest_claims[1:20]
)

cat("\n20 LARGEST CLAIM RECORDS\n")

print(top_20_claims, row.names = FALSE)

# Mean excess measures the average amount by which claims
# exceed a particular threshold.
#
# Formula:
# Average of (claim amount - threshold)
# for claims greater than the threshold.

plot_thresholds <- as.numeric(
  quantile(
    claim_amount,
    probs = seq(0.80, 0.99, by = 0.01)
  )
)

mean_excess <- numeric(length(plot_thresholds))

number_exceeding <- integer(length(plot_thresholds))

for (i in seq_along(plot_thresholds)) {
  
  # Select claims above threshold.
  exceedances <- claim_amount[
    claim_amount > plot_thresholds[i]
  ]
  
  # Record the number of claims above threshold.
  number_exceeding[i] <- length(exceedances)
  
  # Calculate average excess above threshold.
  mean_excess[i] <- if (length(exceedances) > 0) {
    mean(exceedances - plot_thresholds[i])
  } else {
    NA
  }
}

plot(
  plot_thresholds,
  mean_excess,
  type = "b",
  pch = 19,
  xlab = "Claim threshold",
  ylab = "Mean excess above threshold",
  main = "Mean Excess Plot"
)

# Higher thresholds leave fewer claims for tail modelling.

plot(
  plot_thresholds,
  number_exceeding,
  type = "b",
  pch = 19,
  xlab = "Claim threshold",
  ylab = "Number of claims above threshold",
  main = "Number of Claims Exceeding Each Threshold"
)

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

write.csv(
  threshold_analysis,
  "outputs/day10_threshold_analysis.csv",
  row.names = FALSE
)

write.csv(
  top_20_claims,
  "outputs/day10_top_20_claims.csv",
  row.names = FALSE
)

cat("\nFiles created:\n")
cat("outputs/day10_threshold_analysis.csv\n")
cat("outputs/day10_top_20_claims.csv\n")

#An extreme claim analysis was conducted using the 90th, 95th, 97.5th, 
#and 99th percentile thresholds. The analysis revealed that claims exceeding the 
#99th percentile represented approximately 1% of claim records but accounted for 
#37.96% of total claim costs. Furthermore, the mean excess increased as the threshold 
#increased, suggesting substantial upper-tail severity. These findings motivate further 
#investigation using Extreme Value Theory, particularly the Generalized Pareto Distribution. The 95th percentile was selected as an initial candidate threshold,
#subject to further threshold stability and model diagnostics.