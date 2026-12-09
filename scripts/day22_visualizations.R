# Install ggplot2
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)

freMTPL2sev <- read.csv(
  "Actuarial Portfolio/data/freMTPL2sev.csv",
  stringsAsFactors = FALSE
)

claims <- freMTPL2sev$ClaimAmount

if (!dir.exists("outputs/figures")) {
  dir.create("outputs/figures", recursive = TRUE)
}

cat("Number of claims:", length(claims), "\n")
cat("Average claim severity:", mean(claims), "\n")
cat("Median claim severity:", median(claims), "\n")
cat("Largest claim:", max(claims), "\n")

severity_histogram <- ggplot(
  freMTPL2sev,
  aes(x = ClaimAmount)
) +
  geom_histogram(
    bins = 60,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribution of Motor Insurance Claim Severity",
    subtitle = "Historical French motor insurance claim observations",
    x = "Claim amount (monetary unit not verified)",
    y = "Number of claims"
  ) +
  theme_minimal()

print(severity_histogram)

ggsave(
  "outputs/figures/day22_severity_histogram.png",
  severity_histogram,
  width = 10,
  height = 6,
  dpi = 300
)

severity_log_histogram <- ggplot(
  freMTPL2sev,
  aes(x = ClaimAmount)
) +
  geom_histogram(
    bins = 60,
    fill = "darkseagreen",
    color = "white"
  ) +
  scale_x_log10() +
  labs(
    title = "Motor Insurance Claim Severity – Logarithmic Scale",
    subtitle = "Logarithmic scale helps display smaller and larger claims together",
    x = "Claim amount (logarithmic scale)",
    y = "Number of claims"
  ) +
  theme_minimal()

print(severity_log_histogram)

ggsave(
  "outputs/figures/day22_severity_log_histogram.png",
  severity_log_histogram,
  width = 10,
  height = 6,
  dpi = 300
)

severity_log_histogram <- ggplot(
  freMTPL2sev,
  aes(x = ClaimAmount)
) +
  geom_histogram(
    bins = 60,
    fill = "darkseagreen",
    color = "white"
  ) +
  scale_x_log10() +
  labs(
    title = "Motor Insurance Claim Severity – Logarithmic Scale",
    subtitle = "Logarithmic scale helps display smaller and larger claims together",
    x = "Claim amount (logarithmic scale)",
    y = "Number of claims"
  ) +
  theme_minimal()

print(severity_log_histogram)

ggsave(
  "outputs/figures/day22_severity_log_histogram.png",
  severity_log_histogram,
  width = 10,
  height = 6,
  dpi = 300
)

sorted_claims <- sort(claims, decreasing = TRUE)

# Cumulative claim cost
cumulative_cost <- cumsum(sorted_claims)

# Cumulative percentage of total cost
cumulative_cost_percentage <- cumulative_cost / sum(claims) * 100

cumulative_claim_percentage <- seq_along(sorted_claims) /
  length(sorted_claims) * 100

concentration_data <- data.frame(
  Claim_Percentage = cumulative_claim_percentage,
  Cost_Percentage = cumulative_cost_percentage
)

# Concentration chart
concentration_chart <- ggplot(
  concentration_data,
  aes(x = Claim_Percentage, y = Cost_Percentage)
) +
  geom_line(color = "darkred", linewidth = 1) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray"
  ) +
  labs(
    title = "Cumulative Claim Cost Concentration",
    subtitle = "Claims are ranked from largest to smallest",
    x = "Cumulative percentage of claims",
    y = "Cumulative percentage of total claim cost"
  ) +
  theme_minimal()

print(concentration_chart)

ggsave(
  "outputs/figures/day22_claim_cost_concentration.png",
  concentration_chart,
  width = 10,
  height = 6,
  dpi = 300
)


# Calculate reinsurance recoveries for each retention level
retention_levels <- c(10000, 25000, 50000, 100000, 250000)

reinsurance_results <- data.frame()

for (retention in retention_levels) {
  
  recovery <- pmax(claims - retention, 0)
  
  # Calculate the insurer's remaining claim cost
  retained <- claims - recovery
  
  result <- data.frame(
    Retention = retention,
    Insurer_Retained = sum(retained),
    Reinsurance_Recovery = sum(recovery)
  )
  
  reinsurance_results <- rbind(
    reinsurance_results,
    result
  )
}

# Convert the results for plotting
reinsurance_long <- data.frame(
  Retention = rep(reinsurance_results$Retention, 2),
  Party = rep(
    c("Insurer Retained", "Reinsurance Recovery"),
    each = nrow(reinsurance_results)
  ),
  Amount = c(
    reinsurance_results$Insurer_Retained,
    reinsurance_results$Reinsurance_Recovery
  )
)

reinsurance_chart <- ggplot(
  reinsurance_long,
  aes(
    x = factor(Retention),
    y = Amount,
    fill = Party
  )
) +
  geom_col(position = "stack") +
  labs(
    title = "Historical Claim Cost Under Different Reinsurance Retentions",
    subtitle = "Unlimited excess-of-loss scenarios",
    x = "Retention (monetary unit not verified)",
    y = "Claim cost (monetary unit not verified)",
    fill = "Allocation"
  ) +
  theme_minimal()

print(reinsurance_chart)

ggsave(
  "outputs/figures/day22_reinsurance_comparison.png",
  reinsurance_chart,
  width = 10,
  height = 6,
  dpi = 300
)

write.csv(
  reinsurance_results,
  "outputs/day22_reinsurance_chart_data.csv",
  row.names = FALSE
)

model_results <- data.frame(
  Model = c("Lognormal", "Gamma", "GPD"),
  Average_Absolute_Percentage_Error = c(
    39.093645,
    53.782168,
    9.404904
  )
)

model_chart <- ggplot(
  model_results,
  aes(
    x = Model,
    y = Average_Absolute_Percentage_Error,
    fill = Model
  )
) +
  geom_col(width = 0.6) +
  labs(
    title = "Out-of-Sample Model Comparison",
    subtitle = "Average absolute percentage error across five test percentiles",
    x = "Statistical model",
    y = "Average absolute percentage error (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(model_chart)

ggsave(
  "outputs/figures/day22_model_comparison.png",
  model_chart,
  width = 10,
  height = 6,
  dpi = 300
)

write.csv(
  model_results,
  "outputs/day22_model_comparison_chart_data.csv",
  row.names = FALSE
)

# The claim severity distribution is strongly right-skewed.
# Most claims are relatively small

# GPD achieved the lowest average absolute percentage error