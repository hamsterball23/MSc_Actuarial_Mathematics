####### Problem 11.5: Numerical verification of the self-financing condition #######

#################################################################
#### PARAMETERS AND SETUP ####
#################################################################

r <- 0.05
mu1 <- 0.06
sigma1 <- 0.20
s1_0 <- 0.90
mu2 <- 0.04
sigma2 <- 0.25
s2_0 <- 1.10
T_mat <- 1
M_sims <- 1000
steps_list <- c(100, 500, 1000, 5000)
set.seed(2025)

#################################################################
#### HELPER FUNCTIONS ####
#################################################################

# Simulate exact paths for the two-dimensional Black--Scholes model.
# Each row of a matrix corresponds to one simulated path.
sim_bs_2d <- function(
    M, N_steps, T, r, mu1, sigma1, s1_0,
    mu2, sigma2, s2_0) {
  dt <- T / N_steps
  time <- seq(0, T, length.out = N_steps + 1)

  dW1 <- matrix(
    rnorm(M * N_steps, mean = 0, sd = sqrt(dt)),
    nrow = M, ncol = N_steps
  )
  dW2 <- matrix(
    rnorm(M * N_steps, mean = 0, sd = sqrt(dt)),
    nrow = M, ncol = N_steps
  )

  W1 <- cbind(0, t(apply(dW1, 1, cumsum)))
  W2 <- cbind(0, t(apply(dW2, 1, cumsum)))
  time_matrix <- matrix(
    time, nrow = M, ncol = N_steps + 1, byrow = TRUE
  )

  B <- exp(r * time_matrix)
  S1 <- s1_0 * exp(
    (mu1 - 0.5 * sigma1^2) * time_matrix + sigma1 * W1
  )
  S2 <- s2_0 * exp(
    (mu2 - 0.5 * sigma2^2) * time_matrix + sigma2 * W2
  )

  list(
    time = time,
    time_matrix = time_matrix,
    B = B,
    S1 = S1,
    S2 = S2,
    W1 = W1,
    W2 = W2
  )
}

# Exact value process for the self-financing portfolio in Problem 11.4(d).
value_process_c <- function(data, r, mu1, sigma1) {
  log_drift <- 0.5 * (r + mu1) - 0.125 * sigma1^2
  exp(log_drift * data$time_matrix + 0.5 * sigma1 * data$W1)
}

# Return holdings and the direct value process for one of the portfolios.
portfolio_quantities <- function(data, portfolio, r, mu1, sigma1) {
  rows <- nrow(data$B)
  cols <- ncol(data$B)

  if (portfolio == "a") {
    # Problem 11.4(b): h = (2, S2, S1).
    H0 <- matrix(2, nrow = rows, ncol = cols)
    H1 <- data$S2
    H2 <- data$S1
    V <- 2 * (data$B + data$S1 * data$S2)
  } else if (portfolio == "b") {
    # Problem 11.4(a): h = ((S2 - 1)/B, 0, 1/S2).
    H0 <- (data$S2 - 1) / data$B
    H1 <- matrix(0, nrow = rows, ncol = cols)
    H2 <- 1 / data$S2
    V <- data$S2
  } else if (portfolio == "c") {
    # Problem 11.4(d): h = (V/(2B), V/(2S1), 0).
    V <- value_process_c(data, r, mu1, sigma1)
    H0 <- V / (2 * data$B)
    H1 <- V / (2 * data$S1)
    H2 <- matrix(0, nrow = rows, ncol = cols)
  } else {
    stop("Unknown portfolio label.")
  }

  list(H0 = H0, H1 = H1, H2 = H2, V = V)
}

# Compute the terminal budget error using left-endpoint sums.
calc_budget_error <- function(data, portfolio, r, mu1, sigma1) {
  quantities <- portfolio_quantities(data, portfolio, r, mu1, sigma1)
  N_steps <- ncol(data$B) - 1

  dB <- data$B[, -1, drop = FALSE] -
    data$B[, -(N_steps + 1), drop = FALSE]
  dS1 <- data$S1[, -1, drop = FALSE] -
    data$S1[, -(N_steps + 1), drop = FALSE]
  dS2 <- data$S2[, -1, drop = FALSE] -
    data$S2[, -(N_steps + 1), drop = FALSE]

  gains <-
    rowSums(quantities$H0[, seq_len(N_steps), drop = FALSE] * dB) +
    rowSums(quantities$H1[, seq_len(N_steps), drop = FALSE] * dS1) +
    rowSums(quantities$H2[, seq_len(N_steps), drop = FALSE] * dS2)

  V_0 <- quantities$V[, 1]
  V_T <- quantities$V[, N_steps + 1]
  V_T - (V_0 + gains)
}

# Estimate the mean absolute budget error in batches.
estimate_mae_batched <- function(
    M, N_steps, portfolio, batch_size = 250) {
  total_absolute_error <- 0
  simulated <- 0

  while (simulated < M) {
    current_M <- min(batch_size, M - simulated)
    data <- sim_bs_2d(
      current_M, N_steps, T_mat,
      r, mu1, sigma1, s1_0,
      mu2, sigma2, s2_0
    )
    errors <- calc_budget_error(data, portfolio, r, mu1, sigma1)
    total_absolute_error <- total_absolute_error + sum(abs(errors))
    simulated <- simulated + current_M
  }

  total_absolute_error / M
}

# Run one convergence experiment for a portfolio.
convergence_experiment <- function(portfolio) {
  errors <- numeric(length(steps_list))

  for (i in seq_along(steps_list)) {
    errors[i] <- estimate_mae_batched(
      M = M_sims,
      N_steps = steps_list[i],
      portfolio = portfolio
    )
  }

  errors
}

#################################################################
#### HISTOGRAMS FOR N = 1000 ####
#################################################################

N_hist <- 1000
hist_data <- sim_bs_2d(
  M_sims, N_hist, T_mat,
  r, mu1, sigma1, s1_0,
  mu2, sigma2, s2_0
)

hist_errors_a <- calc_budget_error(hist_data, "a", r, mu1, sigma1)
hist_errors_b <- calc_budget_error(hist_data, "b", r, mu1, sigma1)
hist_errors_c <- calc_budget_error(hist_data, "c", r, mu1, sigma1)

par(mfrow = c(1, 3))
hist(
  hist_errors_a,
  breaks = 30,
  col = "salmon",
  border = "white",
  main = "Problem 11.4(b)",
  xlab = "Terminal budget error"
)
abline(v = 0, col = "black", lty = 2, lwd = 2)

hist(
  hist_errors_b,
  breaks = 30,
  col = "salmon",
  border = "white",
  main = "Problem 11.4(a)",
  xlab = "Terminal budget error"
)
abline(v = 0, col = "black", lty = 2, lwd = 2)

hist(
  hist_errors_c,
  breaks = 30,
  col = "skyblue",
  border = "white",
  main = "Problem 11.4(d)",
  xlab = "Terminal budget error"
)
abline(v = 0, col = "black", lty = 2, lwd = 2)
par(mfrow = c(1, 1))

cat("--- Histograms with N = 1000 ---\n")
for (item in list(
    list(label = "Problem 11.4(b)", errors = hist_errors_a),
    list(label = "Problem 11.4(a)", errors = hist_errors_b),
    list(label = "Problem 11.4(d)", errors = hist_errors_c))) {
  cat(sprintf(
    "%s: mean = %.6f, sd = %.6f, mean absolute error = %.6f\n",
    item$label,
    mean(item$errors),
    sd(item$errors),
    mean(abs(item$errors))
  ))
}
cat("\n")

#################################################################
#### CONVERGENCE EXPERIMENTS ####
#################################################################

cat("--- Convergence experiments ---\n")
mae_a <- convergence_experiment("a")
mae_b <- convergence_experiment("b")
mae_c <- convergence_experiment("c")

results <- data.frame(
  N = steps_list,
  dt = T_mat / steps_list,
  problem_11_4_b = mae_a,
  problem_11_4_a = mae_b,
  problem_11_4_d = mae_c
)
print(results, row.names = FALSE)

# Fit a log-log line only for the self-financing portfolio.
fit_c <- lm(log(problem_11_4_d) ~ log(N), data = results)
slope_c <- unname(coef(fit_c)[2])

plot(
  results$N,
  results$problem_11_4_d,
  type = "b",
  log = "xy",
  pch = 19,
  col = "blue",
  lwd = 2,
  xlab = "Number of time steps (N)",
  ylab = "Mean absolute budget error",
  main = "Self-financing portfolio: convergence of budget error",
  panel.first = grid()
)
lines(
  results$N,
  exp(predict(fit_c)),
  col = "red",
  lty = 2,
  lwd = 2
)
legend(
  "topright",
  legend = c(
    "Simulated mean absolute error",
    sprintf("Log-log fit: slope %.3f", slope_c)
  ),
  col = c("blue", "red"),
  lty = c(1, 2),
  pch = c(19, NA),
  lwd = 2,
  bty = "n"
)

# Compare all three portfolios on a common plot.
plot(
  results$N,
  results$problem_11_4_b,
  type = "b",
  log = "xy",
  pch = 16,
  col = "darkorange",
  lwd = 2,
  ylim = range(
    results$problem_11_4_a,
    results$problem_11_4_b,
    results$problem_11_4_d
  ),
  xlab = "Number of time steps (N)",
  ylab = "Mean absolute budget error",
  main = "Comparison of the three portfolios",
  panel.first = grid()
)
lines(
  results$N,
  results$problem_11_4_a,
  type = "b",
  pch = 17,
  col = "firebrick",
  lwd = 2
)
lines(
  results$N,
  results$problem_11_4_d,
  type = "b",
  pch = 15,
  col = "blue",
  lwd = 2
)
legend(
  "right",
  legend = c(
    "Problem 11.4(b): not self-financing",
    "Problem 11.4(a): not self-financing",
    "Problem 11.4(d): self-financing"
  ),
  col = c("darkorange", "firebrick", "blue"),
  lty = 1,
  pch = c(16, 17, 15),
  lwd = 2,
  bty = "n"
)

#################################################################
#### NUMERICAL INTERPRETATION ####
#################################################################

cat("\n--- Interpretation ---\n")
cat(sprintf(
  "Self-financing portfolio, fitted log-log slope: %.4f\n",
  slope_c
))
cat(
  "For Problem 11.4(d), the mean absolute budget error decreases towards ",
  "zero as the time grid is refined. The fitted slope describes the ",
  "observed numerical rate; no theoretical rate is assumed here.\n",
  sep = ""
)
cat(
  "For Problems 11.4(a) and 11.4(b), the mean absolute budget errors do ",
  "not converge to zero. The limiting errors represent the external cash ",
  "flows required by the changing holdings.\n",
  sep = ""
)
cat(
  "Whether a finite-sample histogram is centred at zero is not the ",
  "self-financing criterion. The relevant diagnostic is whether the ",
  "pathwise budget identity is recovered, so that the discretised budget ",
  "error converges to zero as the grid is refined.\n",
  sep = ""
)

