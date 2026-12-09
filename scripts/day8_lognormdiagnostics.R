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

# Keep valid, positive claim amounts.
claim_amount <- claims$ClaimAmount[
  !is.na(claims$ClaimAmount) &
    is.finite(claims$ClaimAmount) &
    claims$ClaimAmount > 0
]

cat("Number of usable claims:", length(claim_amount), "\n")

log_claim_amount <- log(claim_amount)

lognormal_meanlog <- mean(log_claim_amount)

lognormal_sdlog <- sqrt(
  mean((log_claim_amount - lognormal_meanlog)^2)
)

cat("\nLognormal meanlog:", lognormal_meanlog, "\n")
cat("Lognormal sdlog:", lognormal_sdlog, "\n")

# If the Lognormal model is suitable, the log claim amounts
# should look approximately Normal.

hist(
  log_claim_amount,
  breaks = 60,
  probability = TRUE,
  main = "Distribution of Log Claim Amounts",
  xlab = "Natural logarithm of claim amount",
  col = "grey85",
  border = "white"
)

curve(
  dnorm(
    x,
    mean = lognormal_meanlog,
    sd = lognormal_sdlog
  ),
  add = TRUE,
  lwd = 2
)

# A Q-Q plot compares observed log claim amounts with
# theoretical Normal quantiles

qqnorm(
  log_claim_amount,
  main = "Normal Q-Q Plot of Log Claim Amounts",
  pch = 16,
  cex = 0.5
)

qqline(
  log_claim_amount,
  col = "red",
  lwd = 2
)

probabilities <- c(
  0.50,
  0.75,
  0.90,
  0.95,
  0.99,
  0.995,
  0.999
)

observed_percentiles <- as.numeric(
  quantile(claim_amount, probabilities)
)

predicted_percentiles <- qlnorm(
  probabilities,
  meanlog = lognormal_meanlog,
  sdlog = lognormal_sdlog
)

percentile_comparison <- data.frame(
  Percentile = paste0(probabilities * 100, "%"),
  Observed = observed_percentiles,
  Predicted = predicted_percentiles,
  ObservedToPredictedRatio =
    observed_percentiles / predicted_percentiles
)

cat("\nObserved versus predicted percentiles:\n")
print(percentile_comparison, row.names = FALSE)

# Logarithmic axes make both ordinary and large claims
# easier to compare on the same graph.

plot(
  predicted_percentiles,
  observed_percentiles,
  log = "xy",
  pch = 19,
  main = "Observed vs Predicted Claim Percentiles",
  xlab = "Predicted percentile (log scale)",
  ylab = "Observed percentile (log scale)"
)

abline(
  a = 0,
  b = 1,
  col = "red",
  lwd = 2
)

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

write.csv(
  percentile_comparison,
  "outputs/day08_lognormal_percentile_comparison.csv",
  row.names = FALSE
)

cat(
  "\nSaved percentile comparison to",
  "outputs/day08_lognormal_percentile_comparison.csv\n"
)
