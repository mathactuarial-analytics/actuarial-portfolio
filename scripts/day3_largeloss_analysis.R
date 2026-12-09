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

# Prepare valid claim amounts.
claim_amount <- freMTPL2sev$ClaimAmount

claim_amount <- claim_amount[
  !is.na(claim_amount) &
    is.finite(claim_amount) &
    claim_amount > 0
]

claim_ranking <- order(
  claim_amount,
  decreasing = TRUE
)

top_10_claims <- data.frame(
  Rank = 1:10,
  ClaimAmount = claim_amount[claim_ranking[1:10]]
)

print(top_10_claims)

total_claim_cost <- sum(claim_amount)

top_5_share <- (
  sum(claim_amount[claim_ranking[1:5]]) /
    total_claim_cost
) * 100

top_10_share <- (
  sum(claim_amount[claim_ranking[1:10]]) /
    total_claim_cost
) * 100

top_20_share <- (
  sum(claim_amount[claim_ranking[1:20]]) /
    total_claim_cost
) * 100

large_loss_summary <- data.frame(
  Number_of_Claims = c(5, 10, 20),
  Total_Claim_Amount = c(
    sum(claim_amount[claim_ranking[1:5]]),
    sum(claim_amount[claim_ranking[1:10]]),
    sum(claim_amount[claim_ranking[1:20]])
  ),
  Percent_of_Total_Claim_Cost = c(
    top_5_share,
    top_10_share,
    top_20_share
  )
)

print(large_loss_summary)

claim_counts <- c(1, 5, 10, 20, 50, 100)

# Total cost of claims in each group.
group_costs <- sapply(
  claim_counts,
  function(n) {
    sum(claim_amount[claim_ranking[1:n]])
  }
)

# Calculate each group's total claim costs.
group_shares <- (
  group_costs / total_claim_cost
) * 100

# Combine the result
concentration_table <- data.frame(
  Number_of_Largest_Claims = claim_counts,
  Total_Claim_Amount = round(group_costs, 2),
  Percent_of_Total_Claim_Cost = round(group_shares, 2)
)

print(concentration_table)

total_number_of_claims <- length(claim_amount)

percent_of_claims <- (
  claim_counts / total_number_of_claims
) * 100

concentration_table$Percent_of_All_Claims <- round(
  percent_of_claims,
  3
)

print(concentration_table)