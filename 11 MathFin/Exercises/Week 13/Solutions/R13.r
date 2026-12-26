####### Problem 13.4: Greeks and discrete Delta hedging #######

#################################################################
#### PARAMETERS AND SETUP ####
#################################################################

set.seed(2025)

r <- 0.03
mu <- 0.08
sigma <- 0.20
S0 <- 100
K <- 100
T_mat <- 1

#################################################################
#### HELPER FUNCTIONS: BLACK--SCHOLES FORMULAS ####
#################################################################

bs_d1 <- function(S, K, T_rem, r, sigma) {
  (log(S / K) + (r + 0.5 * sigma^2) * T_rem) / (sigma * sqrt(T_rem))
}

bs_price <- function(S, K, T_rem, r, sigma) {
  if (T_rem <= 1e-12) {
    return(pmax(S - K, 0))
  }
  d1 <- bs_d1(S, K, T_rem, r, sigma)
  d2 <- d1 - sigma * sqrt(T_rem)
  S * pnorm(d1) - K * exp(-r * T_rem) * pnorm(d2)
}

bs_delta <- function(S, K, T_rem, r, sigma) {
  if (T_rem <= 1e-12) {
    return(as.numeric(S > K))
  }
  pnorm(bs_d1(S, K, T_rem, r, sigma))
}

bs_gamma <- function(S, K, T_rem, r, sigma) {
  if (T_rem <= 1e-12) {
    return(rep(0, length(S)))
  }
  d1 <- bs_d1(S, K, T_rem, r, sigma)
  dnorm(d1) / (S * sigma * sqrt(T_rem))
}

# Central finite-difference approximations for Delta and Gamma at t = 0.
central_diff_greeks <- function(S_grid, h, K, T_mat, r, sigma) {
  price_up <- bs_price(S_grid + h, K, T_mat, r, sigma)
  price_mid <- bs_price(S_grid, K, T_mat, r, sigma)
  price_down <- bs_price(S_grid - h, K, T_mat, r, sigma)

  list(
    delta = (price_up - price_down) / (2 * h),
    gamma = (price_up - 2 * price_mid + price_down) / (h^2)
  )
}

# Aggregate a fine matrix of Brownian increments (M x N_max) onto a
# coarser nested grid with N_steps steps (N_max must be a multiple of N_steps).
aggregate_increments <- function(dW_fine, N_steps) {
  N_max <- ncol(dW_fine)
  if (N_max %% N_steps != 0) {
    stop("N_max must be an integer multiple of N_steps.")
  }
  if (N_steps == N_max) {
    return(dW_fine)
  }

  agg <- N_max / N_steps
  M_sims <- nrow(dW_fine)
  dW_coarse <- matrix(0, nrow = M_sims, ncol = N_steps)
  for (j in seq_len(N_steps)) {
    cols <- ((j - 1) * agg + 1):(j * agg)
    dW_coarse[, j] <- rowSums(dW_fine[, cols, drop = FALSE])
  }
  dW_coarse
}

# Run discrete Delta hedging for a matrix of Brownian increments dW (M x N_steps).
# Stock evolves under P with drift mu; option price and Delta use r.
# If return_paths = TRUE, returns full trajectories (for a single-path inspection).
run_delta_hedge <- function(
    dW, S0, K, T_mat, r, mu, sigma, return_paths = FALSE) {
  M_sims <- nrow(dW)
  N_steps <- ncol(dW)
  dt <- T_mat / N_steps

  S_curr <- rep(S0, M_sims)
  C_0 <- bs_price(S0, K, T_mat, r, sigma)
  D_0 <- bs_delta(S0, K, T_mat, r, sigma)

  bank <- rep(C_0 - D_0 * S0, M_sims)
  delta_prev <- rep(D_0, M_sims)

  if (return_paths) {
    time_grid <- seq(0, T_mat, length.out = N_steps + 1)
    S_mat <- matrix(0, nrow = M_sims, ncol = N_steps + 1)
    V_mat <- matrix(0, nrow = M_sims, ncol = N_steps + 1)
    C_mat <- matrix(0, nrow = M_sims, ncol = N_steps + 1)
    D_mat <- matrix(0, nrow = M_sims, ncol = N_steps + 1)
    S_mat[, 1] <- S_curr
    V_mat[, 1] <- C_0
    C_mat[, 1] <- C_0
    D_mat[, 1] <- delta_prev
  }

  for (i in seq_len(N_steps)) {
    t_curr <- i * dt
    T_rem <- T_mat - t_curr

    # Exact Black--Scholes transition under P
    S_curr <- S_curr * exp((mu - 0.5 * sigma^2) * dt + sigma * dW[, i])

    # Bank account accrues risk-free interest
    bank <- bank * exp(r * dt)

    # Portfolio value immediately before rebalancing. The self-financing
    # trade leaves this value unchanged.
    V_curr <- bank + delta_prev * S_curr

    # Rebalance at interior grid points
    if (i < N_steps) {
      delta_new <- bs_delta(S_curr, K, T_rem, r, sigma)
      trade_cost <- (delta_new - delta_prev) * S_curr
      bank <- bank - trade_cost
      delta_prev <- delta_new
    }

    if (return_paths) {
      S_mat[, i + 1] <- S_curr
      V_mat[, i + 1] <- V_curr
      C_mat[, i + 1] <- bs_price(S_curr, K, T_rem, r, sigma)
      D_mat[, i + 1] <- delta_prev
    }
  }

  option_payoff <- pmax(S_curr - K, 0)
  pnl <- (bank + delta_prev * S_curr) - option_payoff

  if (return_paths) {
    return(list(
      time = time_grid,
      S = S_mat,
      V_hedge = V_mat,
      C_exact = C_mat,
      Delta = D_mat,
      pnl = pnl
    ))
  }

  pnl
}

#################################################################
#### PART (a): DELTA AND GAMMA ESTIMATION ####
#################################################################

cat("\n=======================================================\n")
cat("--- Part (a): Delta and Gamma estimation ---\n")

S_grid <- seq(80, 120, by = 0.5)
exact_delta <- bs_delta(S_grid, K, T_mat, r, sigma)
exact_gamma <- bs_gamma(S_grid, K, T_mat, r, sigma)

h_values <- c(5, 1, 0.01)
fd_results <- lapply(
  h_values,
  central_diff_greeks,
  S_grid = S_grid, K = K, T_mat = T_mat, r = r, sigma = sigma
)

cat(sprintf("%-8s | %-18s | %-18s\n", "h", "Max |Delta error|", "Max |Gamma error|"))
cat(paste0(paste(rep("-", 52), collapse = ""), "\n"))
for (idx in seq_along(h_values)) {
  max_err_d <- max(abs(fd_results[[idx]]$delta - exact_delta))
  max_err_g <- max(abs(fd_results[[idx]]$gamma - exact_gamma))
  cat(sprintf("%-8.2f | %-18.3e | %-18.3e\n", h_values[idx], max_err_d, max_err_g))
}

colors_a <- c("red", "darkorange", "forestgreen")
lty_a <- c(2, 4, 3)

par(mfrow = c(1, 2))
plot(
  S_grid, exact_delta,
  type = "l", lwd = 2, col = "black",
  main = "Delta: exact versus central differences",
  xlab = "Spot price (s)", ylab = "Delta"
)
for (idx in seq_along(h_values)) {
  lines(S_grid, fd_results[[idx]]$delta, col = colors_a[idx], lty = lty_a[idx], lwd = 2)
}
legend(
  "topleft",
  legend = c("Exact", sprintf("h = %.2f", h_values)),
  col = c("black", colors_a),
  lty = c(1, lty_a),
  lwd = 2,
  bty = "n"
)

plot(
  S_grid, exact_gamma,
  type = "l", lwd = 2, col = "black",
  main = "Gamma: exact versus central differences",
  xlab = "Spot price (s)", ylab = "Gamma"
)
for (idx in seq_along(h_values)) {
  lines(S_grid, fd_results[[idx]]$gamma, col = colors_a[idx], lty = lty_a[idx], lwd = 2)
}
legend(
  "topright",
  legend = c("Exact", sprintf("h = %.2f", h_values)),
  col = c("black", colors_a),
  lty = c(1, lty_a),
  lwd = 2,
  bty = "n"
)
par(mfrow = c(1, 1))

cat(
  "\nObservation:\n",
  "Because central differences have O(h^2) truncation error, h = 0.01 matches\n",
  "the exact Greeks closely, h = 1 has a small error, and h = 5 shows clear\n",
  "bias near the strike K = 100 where curvature (Gamma) is largest.\n",
  sep = ""
)

#################################################################
#### PART (b): DELTA HEDGING SIMULATION ####
#################################################################

cat("\n=======================================================\n")
cat("--- Part (b): Delta hedging simulation ---\n")

# (i) Single-path inspection with N = 100
N_single <- 100
dW_single <- matrix(
  rnorm(N_single, mean = 0, sd = sqrt(T_mat / N_single)),
  nrow = 1, ncol = N_single
)
single_res <- run_delta_hedge(
  dW_single, S0, K, T_mat, r, mu, sigma,
  return_paths = TRUE
)

cat(sprintf(
  "Single path (N = %d): S_T = %.4f, V_T^hedge = %.4f, Payoff = %.4f, P&L = %.4f\n",
  N_single,
  single_res$S[1, N_single + 1],
  single_res$V_hedge[1, N_single + 1],
  max(single_res$S[1, N_single + 1] - K, 0),
  single_res$pnl[1]
))

par(mfrow = c(1, 2))
plot(
  single_res$time, single_res$C_exact[1, ],
  type = "l", col = "black", lwd = 2,
  ylim = range(c(single_res$C_exact[1, ], single_res$V_hedge[1, ])),
  xlab = "Time (t)", ylab = "Value",
  main = "Single path: option value versus hedge"
)
lines(single_res$time, single_res$V_hedge[1, ], col = "blue", lty = 2, lwd = 2)
legend(
  "topleft",
  legend = c("Option value C(t, S_t)", "Replicating portfolio V_t^hedge"),
  col = c("black", "blue"), lty = c(1, 2), lwd = 2, bty = "n"
)

# Plot only the Deltas that were actually held over trading intervals.
plot(
  single_res$time[-length(single_res$time)],
  single_res$Delta[1, -ncol(single_res$Delta)],
  type = "s", col = "darkgreen", lwd = 2,
  ylim = c(0, 1),
  xlab = "Rebalancing time (t)", ylab = "Delta",
  main = "Single path: actually held Delta"
)
par(mfrow = c(1, 1))

# (ii) M = 1000 paths with N = 100 (using nested fine grid of N_max = 500
# so part (c) can reuse the exact same Brownian paths across all N)
M_sims <- 1000
N_values <- c(20, 50, 100, 500)
N_max <- max(N_values)

dW_master <- matrix(
  rnorm(M_sims * N_max, mean = 0, sd = sqrt(T_mat / N_max)),
  nrow = M_sims, ncol = N_max
)

dW_100 <- aggregate_increments(dW_master, 100)
pnl_100 <- run_delta_hedge(dW_100, S0, K, T_mat, r, mu, sigma)

cat(sprintf("\nMonte Carlo (M = %d, N = 100, mu = %.2f, r = %.2f):\n", M_sims, mu, r))
cat(sprintf("  Mean hedging P&L:      %.4f\n", mean(pnl_100)))
cat(sprintf("  Std dev of P&L:        %.4f\n", sd(pnl_100)))
cat(sprintf("  Mean absolute P&L:     %.4f\n", mean(abs(pnl_100))))

hist(
  pnl_100,
  breaks = 30, col = "skyblue", border = "white",
  main = "Delta-hedging P&L (N = 100, M = 1000)",
  xlab = "Terminal P&L"
)
abline(v = 0, col = "red", lwd = 2)

cat(
  "\nObservation:\n",
  "Even though the stock grows at physical drift mu = 0.08 != r = 0.03,\n",
  "the sample mean hedging P&L is typically close to zero. In continuous time,\n",
  "the replicating portfolio matches the option payoff pathwise regardless of mu.\n",
  sep = ""
)

#################################################################
#### PART (c): GAMMA AND REBALANCING FREQUENCY ####
#################################################################

cat("\n=======================================================\n")
cat("--- Part (c): Gamma and rebalancing frequency ---\n")

pnl_list <- vector("list", length(N_values))
names(pnl_list) <- as.character(N_values)
sd_values <- numeric(length(N_values))
mean_values <- numeric(length(N_values))

cat(sprintf("%-8s | %-12s | %-12s | %-12s\n", "N", "Mean P&L", "SD(P&L)", "MAE(P&L)"))
cat(paste0(paste(rep("-", 52), collapse = ""), "\n"))

for (i in seq_along(N_values)) {
  N_curr <- N_values[i]
  dW_curr <- aggregate_increments(dW_master, N_curr)
  pnl_curr <- run_delta_hedge(dW_curr, S0, K, T_mat, r, mu, sigma)

  pnl_list[[i]] <- pnl_curr
  mean_values[i] <- mean(pnl_curr)
  sd_values[i] <- sd(pnl_curr)

  cat(sprintf(
    "%-8d | %-12.4f | %-12.4f | %-12.4f\n",
    N_curr, mean_values[i], sd_values[i], mean(abs(pnl_curr))
  ))
}

# Compare histograms for N = 20 and N = 500
x_lims <- range(c(pnl_list[["20"]], pnl_list[["500"]]))
par(mfrow = c(1, 2))
hist(
  pnl_list[["20"]],
  breaks = 30, col = "salmon", border = "white", xlim = x_lims,
  main = "Coarse rebalancing (N = 20)", xlab = "Terminal P&L"
)
abline(v = 0, col = "black", lty = 2, lwd = 2)

hist(
  pnl_list[["500"]],
  breaks = 30, col = "lightgreen", border = "white", xlim = x_lims,
  main = "Frequent rebalancing (N = 500)", xlab = "Terminal P&L"
)
abline(v = 0, col = "black", lty = 2, lwd = 2)
par(mfrow = c(1, 1))

# Log-log convergence plot of SD(P&L) against N
fit_sd <- lm(log(sd_values) ~ log(N_values))
slope_sd <- unname(coef(fit_sd)[2])

plot(
  N_values, sd_values,
  type = "b", log = "xy", pch = 19, col = "blue", lwd = 2,
  xlab = "Number of rebalancing steps (N)",
  ylab = "Standard deviation of P&L",
  main = "Scaling of discrete Delta-hedging error",
  panel.first = grid()
)
lines(N_values, exp(predict(fit_sd)), col = "red", lty = 2, lwd = 2)
legend(
  "topright",
  legend = c(
    "Simulated SD(P&L)",
    sprintf("Log-log fit: slope = %.3f", slope_sd)
  ),
  col = c("blue", "red"), lty = c(1, 2), pch = c(19, NA), lwd = 2, bty = "n"
)

cat(sprintf("\nEstimated log-log slope of SD(P&L) vs. N: %.4f\n", slope_sd))
cat(
  "A slope close to -0.5 is consistent with an approximately N^(-1/2) ",
  "scaling of the discrete Delta-hedging error.\n",
  sep = ""
)
cat(sprintf(
  "Ratio SD(20)/SD(500) = %.2f (theoretical sqrt(500/20) = %.2f)\n",
  sd_values[1] / sd_values[length(sd_values)],
  sqrt(500 / 20)
))

cat(
  "\nIntuition on Gamma risk:\n",
  "1. Delta hedging matches only the first-order (linear) sensitivity of C(t, S).\n",
  "2. By Taylor expansion, the local P&L over a step dt of a short call hedged with\n",
  "   Delta shares is approximately -0.5 * Gamma * ((dS)^2 - sigma^2 S^2 dt).\n",
  "3. When Gamma is large (especially near the strike close to expiry), large price\n",
  "   moves between rebalancing dates create substantial curvature error.\n",
  "4. Increasing N shrinks dt, reducing the standard deviation of the cumulative\n",
  "   hedging error at rate O(N^(-1/2)).\n",
  sep = ""
)