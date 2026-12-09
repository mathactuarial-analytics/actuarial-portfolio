file_path <- "Actuarial Portfolio/data/freMTPL2freq.csv"

if (!file.exists(file_path)) {
  stop("The frequency CSV is missing. Please upload it to the data folder.")
}

freMTPL2freq <- read.csv(
  file_path,
  stringsAsFactors = FALSE
)

cat("FIRST SIX ROWS\n")
print(head(freMTPL2freq))

cat("\nDATASET DIMENSIONS\n")
cat("Number of policies:", nrow(freMTPL2freq), "\n")
cat("Number of variables:", ncol(freMTPL2freq), "\n")

cat("\nVARIABLE NAMES\n")
print(names(freMTPL2freq))

cat("\nDATASET STRUCTURE\n")
str(freMTPL2freq)

cat("\nDESCRIPTIVE STATISTICS\n")
print(summary(freMTPL2freq))

cat("\nMISSING VALUES BY COLUMN\n")
print(colSums(is.na(freMTPL2freq)))

# Count duplicated policy identifiers
cat("\nDUPLICATED POLICY IDENTIFIERS\n")
cat(sum(duplicated(freMTPL2freq$IDpol)), "\n")

# Check for invalid or zero exposure
cat("\nEXPOSURE CHECK\n")
cat("Zero exposure:", sum(freMTPL2freq$Exposure == 0), "\n")
cat("Negative exposure:", sum(freMTPL2freq$Exposure < 0), "\n")

# Overall Claim Frequency

# Calculate total reported claims
total_claims <- sum(freMTPL2freq$ClaimNb)

# Calculate total exposure
total_exposure <- sum(freMTPL2freq$Exposure)

# Calculate crude frequency
crude_frequency <- total_claims / total_exposure

cat("\nOVERALL FREQUENCY RESULTS\n")
cat("Total reported claims:", total_claims, "\n")
cat("Total exposure:", total_exposure, "\n")
cat("Crude claim frequency:", crude_frequency, "\n")

claim_count_distribution <- as.data.frame(
  table(freMTPL2freq$ClaimNb)
)

names(claim_count_distribution) <- c(
  "Number_of_Claims",
  "Number_of_Policies"
)

# Convert claim counts to numeric
claim_count_distribution$Number_of_Claims <- as.numeric(
  as.character(claim_count_distribution$Number_of_Claims)
)

# Calculate percentage of policies
claim_count_distribution$Percentage_of_Policies <-
  claim_count_distribution$Number_of_Policies /
  nrow(freMTPL2freq) * 100

cat("\nPOLICY CLAIM COUNT DISTRIBUTION\n")
print(claim_count_distribution)

zero_claim_percentage <- mean(freMTPL2freq$ClaimNb == 0) * 100

cat(
  "\nPercentage of policies with zero claims:",
  zero_claim_percentage,
  "%\n"
)

# Calculate total claims and exposure
frequency_by_area <- aggregate(
  cbind(ClaimNb, Exposure) ~ Area,
  data = freMTPL2freq,
  FUN = sum
)

# Calculate frequency
frequency_by_area$Claim_Frequency <-
  frequency_by_area$ClaimNb /
  frequency_by_area$Exposure

cat("\nCLAIM FREQUENCY BY AREA\n")
print(frequency_by_area)

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

if (!dir.exists("outputs/figures")) {
  dir.create("outputs/figures", recursive = TRUE)
}

frequency_summary <- data.frame(
  Number_of_Policies = nrow(freMTPL2freq),
  Total_Claims = total_claims,
  Total_Exposure = total_exposure,
  Crude_Frequency = crude_frequency,
  Zero_Claim_Percentage = zero_claim_percentage
)

write.csv(
  frequency_summary,
  "outputs/day23_frequency_summary.csv",
  row.names = FALSE
)

write.csv(
  claim_count_distribution,
  "outputs/day23_claim_count_distribution.csv",
  row.names = FALSE
)

write.csv(
  frequency_by_area,
  "outputs/day23_frequency_by_area.csv",
  row.names = FALSE
)

# ClaimNb records the number of claims associated with
# each policy during its observed exposure period.

# Crude claim frequency is calculated as total claims
# divided by total exposure.

# No observations have been removed or modified.

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)

claim_count_chart <- ggplot(
  claim_count_distribution,
  aes(
    x = factor(Number_of_Claims),
    y = Number_of_Policies
  )
) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Distribution of Claims per Policy",
    subtitle = "French motor insurance frequency dataset",
    x = "Number of claims per policy",
    y = "Number of policies"
  ) +
  theme_minimal()

print(claim_count_chart)

ggsave(
  "outputs/figures/day23_claim_count_distribution.png",
  claim_count_chart,
  width = 10,
  height = 6,
  dpi = 300
)

area_frequency_chart <- ggplot(
  frequency_by_area,
  aes(
    x = Area,
    y = Claim_Frequency
  )
) +
  geom_col(fill = "darkseagreen") +
  labs(
    title = "Historical Claim Frequency by Area",
    subtitle = "Claims per exposure year",
    x = "Geographic area",
    y = "Claim frequency"
  ) +
  theme_minimal()

print(area_frequency_chart)

ggsave(
  "outputs/figures/day23_frequency_by_area.png",
  area_frequency_chart,
  width = 10,
  height = 6,
  dpi = 300
)

# The frequency dataset contains 678,013 policy records
# and 358,499.4 total exposure years.

# Overall observed claim frequency is approximately
# 0.1007 claims per exposure year.

# Approximately 94.98% of policies reported zero claims.

# Area F has the highest observed crude frequency,
# while Area A has the lowest.

# Policy exposure varies, so exposure must be considered
# when estimating expected claim counts.

# The dataset contains no missing values, duplicated
# policy identifiers, or non-positive exposure records.