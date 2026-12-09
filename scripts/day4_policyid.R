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

dim(freMTPL2sev)

head(freMTPL2sev)

# Total number of claim records
total_records <- nrow(freMTPL2sev)

# Number of unique policy IDs
unique_policies <- length(unique(freMTPL2sev$IDpol))

# Count rows that appeared before
repeated_id_rows <- sum(duplicated(freMTPL2sev$IDpol))

cat("Total claim records:", total_records, "\n")
cat("Unique policy IDs:", unique_policies, "\n")
cat("Rows with previously seen policy IDs:", repeated_id_rows, "\n")

# Group the data by policy ID 
claims_per_policy <- aggregate(
  ClaimAmount ~ IDpol,
  data = freMTPL2sev,
  FUN = length
)

names(claims_per_policy)[2] <- "NumberOfClaims"

summary(claims_per_policy$NumberOfClaims)

table(claims_per_policy$NumberOfClaims)

unique_amounts_per_policy <- aggregate(
  ClaimAmount ~ IDpol,
  data = freMTPL2sev,
  FUN = function(x) length(unique(x))
)

names(unique_amounts_per_policy)[2] <- "NumberOfUniqueClaimAmounts"

# Policy IDs that have more than one distinct amount
ids_with_different_amounts <- sum(
  unique_amounts_per_policy$NumberOfUniqueClaimAmounts > 1
)

# Repeated records but only one amount
ids_with_one_amount <- sum(
  claims_per_policy$NumberOfClaims > 1 &
    unique_amounts_per_policy$NumberOfUniqueClaimAmounts == 1
)

# Display the results
cat(
  "Policy IDs with multiple distinct claim amounts:",
  ids_with_different_amounts, "\n"
)

cat(
  "Repeated policy IDs with only one distinct amount:",
  ids_with_one_amount, "\n"
)

exact_duplicates <- freMTPL2sev[
  duplicated(freMTPL2sev),
]

# Count the duplicate rows
cat(
  "Number of exact duplicate rows:",
  nrow(exact_duplicates), "\n"
)

# First 10 duplicate rows
head(exact_duplicates, 10)

# The dataset contains 26,639 claim records and 24,950 unique policy IDs.
# Some policy IDs occur multiple times.
#
# There are 1,174 policy IDs with multiple distinct claim amounts.
# There are 205 repeated policy IDs with only one distinct claim amount.
# There are 255 exact duplicate rows.