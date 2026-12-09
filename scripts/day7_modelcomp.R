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

freMTPL2sev <- read.csv(file_path[1])

claim_amount <- freMTPL2sev$ClaimAmount[
  !is.na(freMTPL2sev$ClaimAmount) &
    is.finite(freMTPL2sev$ClaimAmount) &
    freMTPL2sev$ClaimAmount > 0
]

cat("Number of claims:", length(claim_amount), "\n")

log_claim_amount <- log(claim_amount)

lognormal_meanlog <- mean(log_claim_amount)

lognormal_sdlog <- sqrt(
  mean((log_claim_amount - lognormal_meanlog)^2)
)

# Estimate the Gamma shape parameter
gamma_s <- log(mean(claim_amount)) -
  mean(log_claim_amount)

gamma_shape <- uniroot(
  function(shape) {
    log(shape) - digamma(shape) - gamma_s
  },
  interval = c(0.000001, 1000000)
)$root

# The Gamma rate is shape divided by the sample mean
gamma_rate <- gamma_shape / mean(claim_amount)

lognormal_loglik <- sum(
  dlnorm(
    claim_amount,
    meanlog = lognormal_meanlog,
    sdlog = lognormal_sdlog,
    log = TRUE
  )
)

gamma_loglik <- sum(
  dgamma(
    claim_amount,
    shape = gamma_shape,
    rate = gamma_rate,
    log = TRUE
  )
)

number_parameters <- 2

lognormal_aic <- 2 * number_parameters -
  2 * lognormal_loglik

gamma_aic <- 2 * number_parameters -
  2 * gamma_loglik

model_comparison <- data.frame(
  Distribution = c("Lognormal", "Gamma"),
  LogLikelihood = c(
    lognormal_loglik,
    gamma_loglik
  ),
  NumberOfParameters = c(2, 2),
  AIC = c(
    lognormal_aic,
    gamma_aic
  )
)

print(model_comparison)

# Identify the model with the lower AIC
if (lognormal_aic < gamma_aic) {
  cat("\nLower AIC: Lognormal\n")
} else if (gamma_aic < lognormal_aic) {
  cat("\nLower AIC: Gamma\n")
} else {
  cat("\nBoth models have equal AIC.\n")
}

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

write.csv(
  model_comparison,
  "outputs/day07_model_comparison.csv",
  row.names = FALSE
)

cat("\nResults saved to outputs/day07_model_comparison.csv\n")