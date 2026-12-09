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

stopifnot(
  all(c("IDpol", "ClaimAmount") %in% names(freMTPL2sev))
)

claim_amount <- freMTPL2sev$ClaimAmount[
  !is.na(freMTPL2sev$ClaimAmount) &
    is.finite(freMTPL2sev$ClaimAmount) &
    freMTPL2sev$ClaimAmount > 0
]

cat("Number of usable claims:", length(claim_amount), "\n")
cat("\nClaim amount summary:\n")
print(summary(claim_amount))

log_claim_amount <- log(claim_amount)

lognormal_meanlog <- mean(log_claim_amount)

lognormal_sdlog <- sqrt(
  mean((log_claim_amount - lognormal_meanlog)^2)
)

lognormal_parameters <- c(
  meanlog = lognormal_meanlog,
  sdlog = lognormal_sdlog
)

cat("\nLognormal parameter estimates:\n")
print(lognormal_parameters)

gamma_s <- log(mean(claim_amount)) -
  mean(log_claim_amount)

gamma_shape <- uniroot(
  function(shape) {
    log(shape) - digamma(shape) - gamma_s
  },
  interval = c(0.000001, 1000000)
)$root

gamma_rate <- gamma_shape / mean(claim_amount)

gamma_parameters <- c(
  shape = gamma_shape,
  rate = gamma_rate
)

cat("\nGamma parameter estimates:\n")
print(gamma_parameters)

stopifnot(
  all(is.finite(lognormal_parameters)),
  all(lognormal_parameters > 0),
  all(is.finite(gamma_parameters)),
  all(gamma_parameters > 0)
)

cat("\nBoth sets of parameter estimates are valid.\n")

upper_limit <- as.numeric(
  quantile(claim_amount, 0.99)
)

x_values <- seq(
  from = min(claim_amount),
  to = upper_limit,
  length.out = 500
)

# Plot the Claim severity density.
hist(
  claim_amount,
  breaks = 100,
  probability = TRUE,
  xlim = c(0, upper_limit),
  main = "Observed and Fitted Claim Severity",
  xlab = "Claim amount",
  col = "grey85",
  border = "white"
)

# Add the Lognormal density curve
lines(
  x_values,
  dlnorm(
    x_values,
    meanlog = lognormal_parameters["meanlog"],
    sdlog = lognormal_parameters["sdlog"]
  ),
  lwd = 2,
  lty = 1
)

# Add the Gamma density curve
lines(
  x_values,
  dgamma(
    x_values,
    shape = gamma_parameters["shape"],
    rate = gamma_parameters["rate"]
  ),
  lwd = 2,
  lty = 2
)

# Identify each fitted distribution
legend(
  "topright",
  legend = c("Lognormal", "Gamma"),
  lty = c(1, 2),
  lwd = 2,
  bty = "n"
)

if (!dir.exists("outputs")) {
  dir.create("outputs")
}

parameter_summary <- data.frame(
  Distribution = c("Lognormal", "Lognormal", "Gamma", "Gamma"),
  Parameter = c("meanlog", "sdlog", "shape", "rate"),
  Estimate = c(
    lognormal_parameters["meanlog"],
    lognormal_parameters["sdlog"],
    gamma_parameters["shape"],
    gamma_parameters["rate"]
  )
)

write.csv(
  parameter_summary,
  "outputs/day06_distribution_parameters.csv",
  row.names = FALSE
)

cat("\nSaved parameter estimates to outputs/day06_distribution_parameters.csv\n")
cat("\nscript completed.\n")
