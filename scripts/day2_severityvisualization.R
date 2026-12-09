csv_candidates <- list.files(
  path = ".",
  pattern = "^freMTPL2sev\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(csv_candidates) == 0) {
  stop("CSV not found. Check the Files pane.")
}

freMTPL2sev <- read.csv(
  csv_candidates[1],
  stringsAsFactors = FALSE
)

if (!"ClaimAmount" %in% names(freMTPL2sev)) {
  stop("ClaimAmount column not found.")
}

claim_amount <- freMTPL2sev$ClaimAmount

claim_amount <- claim_amount[
  !is.na(claim_amount) &
    is.finite(claim_amount) &
    claim_amount > 0
]

# Number of valid claim amounts.
length(claim_amount)

hist(
  claim_amount,
  breaks = 50,
  main = "Distribution of Motor Insurance Claim Amounts",
  xlab = "Claim Amount",
  ylab = "Number of Claims"
)

hist(
  log10(claim_amount),
  breaks = 50,
  main = "Distribution of Log10 Claim Amounts",
  xlab = "Log10 of Claim Amount",
  ylab = "Number of Claims"
)

boxplot(
  claim_amount,
  main = "Motor Insurance Claim Severity",
  ylab = "Claim Amount",
  col = "lightblue"
)

p99 <- as.numeric(
  quantile(claim_amount, probs = 0.99)
)

# 99th percentile
print(p99)

top_claims <- claim_amount >= p99

# Number of claims that meet condition
number_top_claims <- sum(top_claims)

print(number_top_claims)

top_claim_share <- (
  sum(claim_amount[top_claims]) /
    sum(claim_amount)
) * 100

print(top_claim_share)

mean_claim <- mean(claim_amount)
median_claim <- median(claim_amount)

mean_median_ratio <- mean_claim / median_claim

print(mean_claim)
print(median_claim)
print(mean_median_ratio)
