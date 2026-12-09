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

# Mark each row that exactly repeats an earlier row.
# This flags repeated IDpol + ClaimAmount combinations.
duplicate_flag <- duplicated(claims)

cat("Total rows:", nrow(claims), "\n")
cat("Exact duplicate rows after first occurrence:",
    sum(duplicate_flag), "\n")

duplicate_values <- claims[
  duplicated(claims) |
    duplicated(claims, fromLast = TRUE),
]

duplicate_values <- duplicate_values[
  order(duplicate_values$IDpol),
]

print(head(duplicate_values, 30))

# Count how many times each IDpol + ClaimAmount occur
combination_counts <- aggregate(
  rep(1, nrow(claims)),
  by = list(
    IDpol = claims$IDpol,
    ClaimAmount = claims$ClaimAmount
  ),
  FUN = sum
)

names(combination_counts)[3] <- "RecordCount"

repeated_combinations <- combination_counts[
  combination_counts$RecordCount > 1,
]

cat("\nRepeated IDpol + ClaimAmount combinations:",
    nrow(repeated_combinations), "\n")

print(
  head(
    repeated_combinations[
      order(-repeated_combinations$RecordCount),
    ],
    20
  )
)

# These policies were selected because they had
# repeated IDpol + ClaimAmount combinations.
policies_to_review <- c(
  2262511,
  93954,
  2282134,
  4126439
)

selected_policy_records <- claims[
  claims$IDpol %in% policies_to_review,
]

selected_policy_records <- selected_policy_records[
  order(
    selected_policy_records$IDpol,
    selected_policy_records$ClaimAmount
  ),
]

print(selected_policy_records)

policy_review_summary <- do.call(
  rbind,
  lapply(
    policies_to_review,
    function(policy_id) {
      policy_claims <- claims$ClaimAmount[
        claims$IDpol == policy_id
      ]
      
      data.frame(
        IDpol = policy_id,
        RecordCount = length(policy_claims),
        DistinctAmounts = length(unique(policy_claims))
      )
    }
  )
)

cat("\nPolicy review summary:\n")
print(policy_review_summary)

for (policy_id in policies_to_review) {
  
  policy_claims <- claims$ClaimAmount[
    claims$IDpol == policy_id
  ]
  
  cat("\n----------------------------------\n")
  cat("Policy ID:", policy_id, "\n")
  cat("Total records:", length(policy_claims), "\n")
  cat("Distinct amounts:", length(unique(policy_claims)), "\n")
  
  amount_counts <- sort(
    table(policy_claims),
    decreasing = TRUE
  )
  
  print(amount_counts)
}

duplicate_flag <- duplicated(claims)

duplicate_record_cost <- sum(
  claims$ClaimAmount[duplicate_flag]
)

total_claim_cost <- sum(claims$ClaimAmount)

cat(
  "Exact duplicate rows:", sum(duplicate_flag), "\n"
)

cat(
  "Claim cost in repeated rows:",
  round(duplicate_record_cost, 2), "\n"
)

cat(
  "Total claim cost:",
  round(total_claim_cost, 2), "\n"
)

cat(
  "Repeated rows' share of total claim cost (%):",
  round(100 * duplicate_record_cost / total_claim_cost, 4),
  "\n"
)

# No rows are deleted in this investigation.
