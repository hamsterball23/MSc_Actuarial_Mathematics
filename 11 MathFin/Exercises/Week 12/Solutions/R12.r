####### Problem 12.6: Monte Carlo pricing and error analysis #######

#################################################################
#### HELPER FUNCTIONS ####
#################################################################

# Exact Black--Scholes price of a European call option.
bs_call_price <- function(S0, K, r, sigma, T) {
  d1 <- (log(S0 / K) + (r + 0.5 * sigma^2) * T) /
    (sigma * sqrt(T))
  d2 <- d1 - sigma * sqrt(T)
  S0 * pnorm(d1) - K * exp(-r * T) * pnorm(d2)
}

# Monte Carlo summary for a vector of discounted payoffs.
mc_summary <- function(discounted_payoffs, exact_price = NA_real_) {
  N <- length(discounted_payoffs)
  estimate <- mean(discounted_payoffs)
  standard_error <- sd(discounted_payoffs) / sqrt(N)
  lower <- estimate - 1.96 * standard_error
  upper <- estimate + 1.96 * standard_error

  c(
    N = N,
    estimate = estimate,
    standard_error = standard_error,
    ci_lower = lower,
    ci_upper = upper,
    absolute_error = if (is.na(exact_price)) {
      NA_real_
    } else {
      abs(estimate - exact_price)
    },
    exact_in_interval = if (is.na(exact_price)) {
      NA_real_
    } else {
      as.numeric(lower <= exact_price && exact_price <= upper)
    }
  )
}

# Verify that T is an integer multiple of dt.
number_of_steps <- function(T, dt) {
  K_steps <- round(T / dt)
  if (abs(K_steps * dt - T) > 1e-12) {
    stop("T must be an integer multiple of dt.")
  }
  K_steps
}

# Price the lookback and Asian options in batches. The fine Brownian
# increments are aggregated to obtain the coarse increments, so the two
# lookback estimators use common random numbers and nested grids.
price_exotics_batched <- function(
    S0, K_lookback, K_asian, r, sigma, T,
    dt_fine, dt_coarse, N_sim, batch_size = 500) {
  K_fine <- number_of_steps(T, dt_fine)
  K_coarse <- number_of_steps(T, dt_coarse)
  aggregation_factor <- round(dt_coarse / dt_fine)

  if (abs(aggregation_factor * dt_fine - dt_coarse) > 1e-12) {
    stop("dt_coarse must be an integer multiple of dt_fine.")
  }
  if (K_fine != K_coarse * aggregation_factor) {
    stop("The coarse grid must be nested in the fine grid.")
  }

  discounted_lookback_fine <- numeric(N_sim)
  discounted_lookback_coarse <- numeric(N_sim)
  discounted_asian <- numeric(N_sim)
  first_index <- 1

  while (first_index <= N_sim) {
    last_index <- min(first_index + batch_size - 1, N_sim)
    current_N <- last_index - first_index + 1

    dW_fine <- matrix(
      rnorm(current_N * K_fine, mean = 0, sd = sqrt(dt_fine)),
      nrow = current_N,
      ncol = K_fine
    )

    log_increments_fine <-
      (r - 0.5 * sigma^2) * dt_fine + sigma * dW_fine
    log_paths_fine <- cbind(0, t(apply(log_increments_fine, 1, cumsum)))
    S_fine <- S0 * exp(log_paths_fine)

    max_fine <- apply(S_fine, 1, max)
    lookback_fine <- pmax(max_fine - K_lookback, 0)

    # Trapezoidal approximation of (1/T) * integral_0^T S_t dt.
    trapezoidal_integral <- dt_fine * (
      0.5 * S_fine[, 1] +
      rowSums(S_fine[, 2:K_fine, drop = FALSE]) +
      0.5 * S_fine[, K_fine + 1]
    )
    arithmetic_average <- trapezoidal_integral / T
    asian <- pmax(arithmetic_average - K_asian, 0)

    coarse_indices <- seq(1, K_fine + 1, by = aggregation_factor)
    S_coarse <- S_fine[, coarse_indices, drop = FALSE]
    max_coarse <- apply(S_coarse, 1, max)
    lookback_coarse <- pmax(max_coarse - K_lookback, 0)

    index <- first_index:last_index
    discount_factor <- exp(-r * T)
    discounted_lookback_fine[index] <- discount_factor * lookback_fine
    discounted_lookback_coarse[index] <- discount_factor * lookback_coarse
    discounted_asian[index] <- discount_factor * asian

    first_index <- last_index + 1
  }

  paired_difference <-
    discounted_lookback_fine - discounted_lookback_coarse

  list(
    lookback_fine = mc_summary(discounted_lookback_fine),
    lookback_coarse = mc_summary(discounted_lookback_coarse),
    asian = mc_summary(discounted_asian),
    lookback_difference = c(
      estimate = mean(paired_difference),
      standard_error = sd(paired_difference) / sqrt(N_sim)
    )
  )
}

#################################################################
#### PARAMETERS ####
#################################################################

r <- 0.03
sigma <- 0.20
T_mat <- 1
K_call <- 100
S0_values <- c(80, 100, 120)
N_values <- c(100, 1000, 10000, 100000)
set.seed(2026)

#################################################################
#### PART (a): EUROPEAN CALL OPTION ####
#################################################################

# For each S0, simulate one master sample of 100,000 discounted payoffs
# and use nested prefixes. This makes the comparison across N easier to
# interpret while preserving the correct Monte Carlo estimator for each N.
call_results <- data.frame()

for (S0 in S0_values) {
  exact_price <- bs_call_price(S0, K_call, r, sigma, T_mat)
  Z_master <- rnorm(max(N_values))
  S_T_master <- S0 * exp(
    (r - 0.5 * sigma^2) * T_mat +
      sigma * sqrt(T_mat) * Z_master
  )
  discounted_payoffs_master <-
    exp(-r * T_mat) * pmax(S_T_master - K_call, 0)

  for (N in N_values) {
    summary_N <- mc_summary(
      discounted_payoffs_master[seq_len(N)],
      exact_price = exact_price
    )

    call_results <- rbind(
      call_results,
      data.frame(
        S0 = S0,
        N = N,
        exact_price = exact_price,
        estimate = summary_N["estimate"],
        standard_error = summary_N["standard_error"],
        ci_lower = summary_N["ci_lower"],
        ci_upper = summary_N["ci_upper"],
        absolute_error = summary_N["absolute_error"],
        exact_in_interval = as.logical(summary_N["exact_in_interval"])
      )
    )
  }
}

cat("--- Part (a): European call option ---\n")
print(call_results, row.names = FALSE, digits = 5)
cat(
  "\nThe confidence intervals are approximate 95% intervals based on the CLT.\n",
  "Coverage is not guaranteed in any single simulation experiment.\n\n",
  sep = ""
)

# Plot absolute errors and standard errors. A small positive plotting floor
# avoids log(0) if a realised absolute error happens to be numerically zero.
plot_floor <- .Machine$double.eps
par(mfrow = c(2, 3))

for (S0 in S0_values) {
  current <- call_results[call_results$S0 == S0, ]
  plot(
    current$N,
    pmax(current$absolute_error, plot_floor),
    type = "b",
    log = "xy",
    pch = 19,
    col = "darkorange",
    xlab = "Number of paths (N)",
    ylab = "Absolute pricing error",
    main = sprintf("Absolute error, S0 = %d", S0),
    panel.first = grid()
  )
}

for (S0 in S0_values) {
  current <- call_results[call_results$S0 == S0, ]
  fit_se <- lm(log(standard_error) ~ log(N), data = current)
  slope_se <- unname(coef(fit_se)[2])

  plot(
    current$N,
    current$standard_error,
    type = "b",
    log = "xy",
    pch = 19,
    col = "blue",
    xlab = "Number of paths (N)",
    ylab = "Estimated standard error",
    main = sprintf("SE, S0 = %d; slope %.3f", S0, slope_se),
    panel.first = grid()
  )
  lines(
    current$N,
    exp(predict(fit_se)),
    col = "red",
    lty = 2,
    lwd = 2
  )
}
par(mfrow = c(1, 1))

cat("Estimated log-log slopes of the standard error:\n")
for (S0 in S0_values) {
  current <- call_results[call_results$S0 == S0, ]
  slope_se <- unname(
    coef(lm(log(standard_error) ~ log(N), data = current))[2]
  )
  cat(sprintf("  S0 = %3d: slope = %.4f\n", S0, slope_se))
}
cat(
  "The estimated standard error displays the theoretical N^(-1/2) rate ",
  "most clearly. The realised pricing error also has stochastic order ",
  "N^(-1/2), but a single realised error sequence can be irregular and ",
  "need not decrease monotonically.\n\n",
  sep = ""
)

#################################################################
#### PART (b): PATH-DEPENDENT OPTIONS ####
#################################################################

S0_exotic <- 100
N_exotic <- 10000
dt_fine <- 0.001
dt_coarse <- 0.1

exotic_results <- price_exotics_batched(
  S0 = S0_exotic,
  K_lookback = 110,
  K_asian = 100,
  r = r,
  sigma = sigma,
  T = T_mat,
  dt_fine = dt_fine,
  dt_coarse = dt_coarse,
  N_sim = N_exotic,
  batch_size = 500
)

cat("--- Part (b): Path-dependent options ---\n")
cat(sprintf(
  "Lookback approximation (dt = %.3f): price = %.5f, SE = %.5f\n",
  dt_fine,
  exotic_results$lookback_fine["estimate"],
  exotic_results$lookback_fine["standard_error"]
))
cat(sprintf(
  "Asian option (dt = %.3f): price = %.5f, SE = %.5f\n",
  dt_fine,
  exotic_results$asian["estimate"],
  exotic_results$asian["standard_error"]
))

cat("\n--- Part (b)(iii): Discretisation bias ---\n")
cat(sprintf(
  "Coarse lookback approximation (dt = %.3f): price = %.5f, SE = %.5f\n",
  dt_coarse,
  exotic_results$lookback_coarse["estimate"],
  exotic_results$lookback_coarse["standard_error"]
))
cat(sprintf(
  "Fine lookback approximation   (dt = %.3f): price = %.5f, SE = %.5f\n",
  dt_fine,
  exotic_results$lookback_fine["estimate"],
  exotic_results$lookback_fine["standard_error"]
))
cat(sprintf(
  "Paired difference (fine - coarse): %.5f, SE = %.5f\n",
  exotic_results$lookback_difference["estimate"],
  exotic_results$lookback_difference["standard_error"]
))
cat(
  "\nBecause the coarse grid is a subset of the fine grid, the maximum over ",
  "the coarse grid is no greater than the maximum over the fine grid on ",
  "every simulated path. Both discrete maxima are bounded above by the ",
  "continuous-time maximum. Coarse monitoring misses peaks between grid ",
  "points and therefore produces a downward discretisation bias.\n",
  sep = ""
)
