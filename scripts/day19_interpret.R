average_severity <- 2278.536

median_severity <- 1172

top_1_percent_cost_share <- 37.9561

top_10_claim_cost_share <- 15.64

top_100_claim_cost_share <- 30.73

largest_claim <- 4075400.60

gpd_testing_error <- 9.404904

lognormal_testing_error <- 39.093645

gamma_testing_error <- 53.782168

actuarial_findings <- data.frame(
  
  Area = c(
    "Pricing",
    "Pricing",
    "Reserving",
    "Reinsurance",
    "Model Selection"
  ),
  
  Finding = c(
    "Average severity exceeds median severity",
    "Claim severity had a substantial right tail",
    "Top 1% of claims accounted for approximately 37.96% of costs",
    "Largest individual claim exceeded 4 million",
    "GPD had the lowest testing percentile error"
  ),
  
  BusinessImplication = c(
    "Large claims materially influence average claim costs",
    "Extreme claim severity should be considered in pricing assumptions",
    "A small number of claims can materially affect total claims expenditure",
    "Large individual claims may create financial volatility",
    "GPD may provide a more suitable representation of extreme claim severity"
  ),
  
  Recommendation = c(
    "Monitor average severity and the distribution of claim amounts",
    "Consider tail risk when developing pricing assumptions",
    "Monitor large claims and assess their impact on expected claims obligations",
    "Evaluate excess of loss reinsurance arrangements",
    "Continue validating GPD performance using independent data"
  )
)

print(actuarial_findings)

project_summary <- data.frame(
  
  Metric = c(
    "Average Severity",
    "Median Severity",
    "Top 1% Claim Cost Share",
    "Top 10 Claims Cost Share",
    "Top 100 Claims Cost Share",
    "Largest Claim",
    "GPD Testing Error",
    "Lognormal Testing Error",
    "Gamma Testing Error"
  ),
  
  Result = c(
    average_severity,
    median_severity,
    top_1_percent_cost_share,
    top_10_claim_cost_share,
    top_100_claim_cost_share,
    largest_claim,
    gpd_testing_error,
    lognormal_testing_error,
    gamma_testing_error
  )
)

# Decimal notation
project_summary$Result <- round(
  project_summary$Result,
  2
)

print(project_summary, row.names = FALSE)

write.csv(
  actuarial_findings,
  "outputs/day19_actuarial_business_findings.csv",
  row.names = FALSE
)

write.csv(
  project_summary,
  "outputs/day19_project_summary.csv",
  row.names = FALSE
)