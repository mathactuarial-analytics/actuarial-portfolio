csv_candidates <- list.files(
  path = ".",
  pattern = "^freMTPL2sev\\.csv$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

if (length(csv_candidates) == 0) {
  stop("CSV not found. Check the Files pane and project folder.")
}

csv_path <- csv_candidates[1]

print(csv_path)

freMTPL2sev <- read.csv(
  csv_path,
  stringsAsFactors = FALSE
)

head(freMTPL2sev)

# Count rows and columns.
dim(freMTPL2sev)

names(freMTPL2sev)

# Check variable types and structure.
str(freMTPL2sev)

# Count missing values in each column.
colSums(is.na(freMTPL2sev))

# Count rows that are exact duplicates.
sum(duplicated(freMTPL2sev))

# Confirm that the claim amount column exists.
if (!"ClaimAmount" %in% names(freMTPL2sev)) {
  stop("ClaimAmount column not found. Check names(freMTPL2sev).")
}

# Count claim amounts that are zero or negative.
sum(freMTPL2sev$ClaimAmount <= 0, na.rm = TRUE)

summary(freMTPL2sev$ClaimAmount)

quantile(
  freMTPL2sev$ClaimAmount,
  probs = c(0, 0.25, 0.50, 0.75, 1),
  na.rm = TRUE
)

# Mean claim amount.
mean(freMTPL2sev$ClaimAmount, na.rm = TRUE)

# Median claim amount.
median(freMTPL2sev$ClaimAmount, na.rm = TRUE)

# Standard deviation
sd(freMTPL2sev$ClaimAmount, na.rm = TRUE)

largest_claims <- freMTPL2sev[
  order(freMTPL2sev$ClaimAmount, decreasing = TRUE),
]

head(largest_claims, 10)
# Summary
summary(freMTPL2sev$ClaimAmount)

# Average claim amount
mean(freMTPL2sev$ClaimAmount, na.rm = TRUE)

# Median claim amount
median(freMTPL2sev$ClaimAmount, na.rm = TRUE)

# Check for missing values
colSums(is.na(freMTPL2sev))

#Largest claim amount
max(freMTPL2sev$ClaimAmount, na.rm = TRUE)

