####### Problem 10.8: The Euler--Maruyama scheme for SDEs #######

#################################################################
#### HELPER FUNCTIONS ####
#################################################################

# Return the number of time steps and verify that T is a multiple of dt.
number_of_steps <- function(T, dt) {
  K <- round(T / dt)
  if (abs(K * dt - T) > 1e-12) {
    stop("T must be an integer multiple of dt.")
  }
  K
}

# Simulate Brownian increments. Each row corresponds to one path.
simulate_brownian_increments <- function(N, T, dt) {
  K <- number_of_steps(T, dt)
  matrix(
    rnorm(N * K, mean = 0, sd = sqrt(dt)),
    nrow = N,
    ncol = K
  )
}

# Euler--Maruyama simulation for a scalar SDE.
# The functions drift_fun and diffusion_fun accept (time, state).
euler_maruyama <- function(
    initial_value, T, dt, dW, drift_fun, diffusion_fun,
    stop_threshold = Inf) {
  K <- number_of_steps(T, dt)
  N <- nrow(dW)

  if (ncol(dW) != K) {
    stop("The increment matrix has the wrong number of columns.")
  }

  paths <- matrix(NA_real_, nrow = N, ncol = K + 1)
  paths[, 1] <- initial_value
  active <- rep(TRUE, N)

  for (j in seq_len(K)) {
    t_j <- (j - 1) * dt
    active_indices <- which(active)

    if (length(active_indices) == 0) {
      break
    }

    x_j <- paths[active_indices, j]
    next_values <-
      x_j +
      drift_fun(t_j, x_j) * dt +
      diffusion_fun(t_j, x_j) * dW[active_indices, j]

    valid <- is.finite(next_values) & abs(next_values) <= stop_threshold
    paths[active_indices[valid], j + 1] <- next_values[valid]

    stopped_indices <- active_indices[!valid]
    if (length(stopped_indices) > 0) {
      active[stopped_indices] <- FALSE
    }
  }

  paths
}

# Construct Brownian paths from increments.
brownian_paths_from_increments <- function(dW) {
  cbind(0, t(apply(dW, 1, cumsum)))
}

# Estimate the mean pathwise maximum error for geometric Brownian motion
# in batches, thereby avoiding several very large matrices in memory.
estimate_gbm_error <- function(
    N, T, dt, alpha, sigma, s0, batch_size = 100) {
  total_error <- 0
  first_plot <- NULL
  first_exact <- NULL
  simulated <- 0

  drift_gbm <- function(t, x) alpha * x
  diffusion_gbm <- function(t, x) sigma * x
  time_grid <- seq(0, T, by = dt)

  while (simulated < N) {
    current_N <- min(batch_size, N - simulated)
    dW <- simulate_brownian_increments(current_N, T, dt)
    W <- brownian_paths_from_increments(dW)

    euler_paths <- euler_maruyama(
      initial_value = s0,
      T = T,
      dt = dt,
      dW = dW,
      drift_fun = drift_gbm,
      diffusion_fun = diffusion_gbm
    )

    exact_paths <- s0 * exp(
      outer(rep(1, current_N), (alpha - 0.5 * sigma^2) * time_grid) +
      sigma * W
    )

    pathwise_errors <- apply(abs(euler_paths - exact_paths), 1, max)
    total_error <- total_error + sum(pathwise_errors)

    if (is.null(first_plot)) {
      first_plot <- euler_paths[1, ]
      first_exact <- exact_paths[1, ]
    }

    simulated <- simulated + current_N
  }

  list(
    mean_max_error = total_error / N,
    euler_path = first_plot,
    exact_path = first_exact,
    time_grid = time_grid
  )
}

# Stop a transformed exact path when Brownian motion reaches or crosses 1.
transformed_explosion_path <- function(W) {
  result <- 1 / (1 - W)
  crossing <- which(W >= 1)

  if (length(crossing) > 0) {
    first_crossing <- crossing[1]
    result[first_crossing:length(result)] <- NA_real_
  }

  result
}

#################################################################
#### SETUP ####
#################################################################

set.seed(2026)

#################################################################
#### PART (a): ORNSTEIN--UHLENBECK PROCESS ####
#################################################################

T_a <- 5
dt_a <- 0.01
N_a <- 5
dW_a <- simulate_brownian_increments(N_a, T_a, dt_a)

drift_ou <- function(t, y) -y
diffusion_ou <- function(t, y) rep(1, length(y))

ou_paths <- euler_maruyama(
  initial_value = 1,
  T = T_a,
  dt = dt_a,
  dW = dW_a,
  drift_fun = drift_ou,
  diffusion_fun = diffusion_ou
)

time_a <- seq(0, T_a, by = dt_a)
matplot(
  time_a,
  t(ou_paths),
  type = "l",
  lty = 1,
  xlab = "Time (t)",
  ylab = "Y(t)",
  main = "Euler--Maruyama paths of the Ornstein--Uhlenbeck process"
)
abline(h = 0, lty = 2, col = "grey40")

cat("--- Part (a): Ornstein--Uhlenbeck process ---\n")
cat(
  "The paths fluctuate around the long-run mean 0. The drift -Y(t) pulls\n",
  "positive values downward and negative values upward.\n\n",
  sep = ""
)

#################################################################
#### PART (b): GEOMETRIC BROWNIAN MOTION ####
#################################################################

alpha_b <- 0.1
sigma_b <- 0.3
s0_b <- 1
T_b <- 1
N_b <- 1000
dt_values_b <- c(0.1, 0.01, 0.001)
results_b <- vector("list", length(dt_values_b))
errors_b <- numeric(length(dt_values_b))

cat("--- Part (b): Geometric Brownian motion ---\n")

par(mfrow = c(1, length(dt_values_b)))
for (i in seq_along(dt_values_b)) {
  current_dt <- dt_values_b[i]
  current_result <- estimate_gbm_error(
    N = N_b,
    T = T_b,
    dt = current_dt,
    alpha = alpha_b,
    sigma = sigma_b,
    s0 = s0_b,
    batch_size = 100
  )

  results_b[[i]] <- current_result
  errors_b[i] <- current_result$mean_max_error

  plot(
    current_result$time_grid,
    current_result$exact_path,
    type = "l",
    col = "black",
    lwd = 2,
    xlab = "Time (t)",
    ylab = "S(t)",
    main = sprintf("dt = %.3f", current_dt)
  )
  lines(
    current_result$time_grid,
    current_result$euler_path,
    col = "red",
    lwd = 1.5,
    lty = 2
  )
  legend(
    "topleft",
    legend = c("Exact", "Euler--Maruyama"),
    col = c("black", "red"),
    lty = c(1, 2),
    lwd = c(2, 1.5),
    bty = "n"
  )

  cat(sprintf(
    "dt = %.3f: estimated mean pathwise maximum error = %.6f\n",
    current_dt,
    errors_b[i]
  ))
}
par(mfrow = c(1, 1))
cat("The error decreases as the time step is reduced.\n\n")

#################################################################
#### PART (c): DOUBLE-WELL MODEL ####
#################################################################

T_c <- 50
N_c <- 5
sigma_c <- 0.5
dt_values_c <- c(0.01, 0.005)

drift_double_well <- function(t, x) x - x^3
diffusion_double_well <- function(t, x) rep(sigma_c, length(x))

par(mfrow = c(1, 2))
for (current_dt in dt_values_c) {
  dW_c <- simulate_brownian_increments(N_c, T_c, current_dt)
  paths_c <- euler_maruyama(
    initial_value = 0,
    T = T_c,
    dt = current_dt,
    dW = dW_c,
    drift_fun = drift_double_well,
    diffusion_fun = diffusion_double_well,
    stop_threshold = 1e6
  )

  time_c <- seq(0, T_c, by = current_dt)
  matplot(
    time_c,
    t(paths_c),
    type = "l",
    lty = 1,
    xlab = "Time (t)",
    ylab = "X(t)",
    main = sprintf("Double-well model, dt = %.3f", current_dt)
  )
  abline(h = c(-1, 1), lty = 2, col = "grey40")
}
par(mfrow = c(1, 1))

cat("--- Part (c): Double-well model ---\n")
cat(
  "The deterministic drift has stable equilibria at -1 and 1 and an\n",
  "unstable equilibrium at 0. The simulated paths spend long periods near\n",
  "the two stable states and occasionally switch between them. Comparing\n",
  "dt = 0.01 with dt = 0.005 provides a basic numerical stability check.\n\n",
  sep = ""
)

#################################################################
#### PART (d): EXPLOSIVE SDE ####
#################################################################

T_d <- 2
dt_d <- 0.001
N_d <- 10
threshold_d <- 1e3
dW_d <- simulate_brownian_increments(N_d, T_d, dt_d)
W_d <- brownian_paths_from_increments(dW_d)

drift_explosive <- function(t, y) y^3
diffusion_explosive <- function(t, y) y^2

euler_d <- euler_maruyama(
  initial_value = 1,
  T = T_d,
  dt = dt_d,
  dW = dW_d,
  drift_fun = drift_explosive,
  diffusion_fun = diffusion_explosive,
  stop_threshold = threshold_d
)

exact_d <- t(apply(W_d, 1, transformed_explosion_path))
time_d <- seq(0, T_d, by = dt_d)

par(mfrow = c(2, 5))
for (i in seq_len(N_d)) {
  finite_values <- c(euler_d[i, ], exact_d[i, ])
  finite_values <- finite_values[is.finite(finite_values)]

  if (length(finite_values) == 0) {
    y_limits <- c(0, 10)
  } else {
    y_limits <- range(finite_values)
    y_limits[1] <- max(y_limits[1], -10)
    y_limits[2] <- min(y_limits[2], 10)
    if (y_limits[1] >= y_limits[2]) {
      y_limits <- c(-1, 10)
    }
  }

  plot(
    time_d,
    exact_d[i, ],
    type = "l",
    col = "black",
    lwd = 2,
    ylim = y_limits,
    xlab = "Time (t)",
    ylab = "Y(t)",
    main = sprintf("Path %d", i)
  )
  lines(
    time_d,
    euler_d[i, ],
    col = "red",
    lty = 2,
    lwd = 1.5
  )
  legend(
    "topleft",
    legend = c("1/(1-W)", "Euler--Maruyama"),
    col = c("black", "red"),
    lty = c(1, 2),
    lwd = c(2, 1.5),
    cex = 0.7,
    bty = "n"
  )
}
par(mfrow = c(1, 1))

cat("--- Part (d): Explosive SDE ---\n")
for (i in seq_len(N_d)) {
  brownian_crossing <- which(W_d[i, ] >= 1)
  crossing_time <- if (length(brownian_crossing) > 0) {
    time_d[brownian_crossing[1]]
  } else {
    NA_real_
  }

  euler_stopping <- which(!is.finite(euler_d[i, ]))
  euler_stopping_time <- if (length(euler_stopping) > 0) {
    time_d[euler_stopping[1]]
  } else {
    NA_real_
  }

  cat(sprintf(
    "Path %d: Brownian crossing time = %s, Euler stopping time = %s\n",
    i,
    ifelse(is.na(crossing_time), "not reached", sprintf("%.4f", crossing_time)),
    ifelse(
      is.na(euler_stopping_time),
      "not reached",
      sprintf("%.4f", euler_stopping_time)
    )
  ))
}

cat(
  "\nItô's formula applied to Z(t)=1/Y(t) gives dZ(t)=-dW(t), so\n",
  "Z(t)=1-W(t) and Y(t)=1/(1-W(t)) up to the explosion time. The\n",
  "transformed path becomes singular when Brownian motion reaches 1. The\n",
  "Euler--Maruyama approximation can only produce finite grid values and\n",
  "therefore becomes very large or numerically unstable near the explosion.\n",
  sep = ""
)
