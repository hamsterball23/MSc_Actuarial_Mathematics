###################################
########## Practical 8.1 ##########
###################################

#########
### a ###
#########

sim_data <- function(
  n, 
  tau, 
  Q, 
  Z0 = 1,
  seed = 2026
){
  set.seed(seed)

  rate_out <- rowSums(Q)   #Rates out of state
  cumP <- t(apply( Q / pmax(rate_out, 1e-300), 1, cumsum)) # cumulative mu_jk / mu_j.

  C <- pmin(runif(n, 0, tau), tau) # observation ends at min(R, tau)
  t <- rep(0, n)
  z <- rep(Z0, n)
  alive <- rate_out[z] > 0     #not absorbed and not yet censored
  jumps <- list()

  while (any(alive)){
    idx <- which(alive)
    t[idx] <- t[idx] + rexp(length(idx), rate_out[z[idx]]) #holding times
    cens <- t[idx] > C[idx]
    alive[idx[cens]] <- FALSE
    idx <- idx[!cens]
    if (length(idx) == 0) break

    u <- runif(length(idx))
    new_z <- 1 + rowSums(u > cumP[z[idx], , drop = FALSE]) #draw next state
    jumps[[length(jumps) + 1]] <- data.frame(id = idx, time = t[idx], from = z[idx], to = new_z)

    z[idx] <- new_z
    alive[idx] <- rate_out[new_z] > 0
  }

  jumps <- do.call(rbind, jumps)
  return(
    list(
      jumps = jumps[order(jumps$id, jumps$time), ],
      C = C,
      Z0 = Z0,
      n = n
    )
  )
}

Q <- matrix(0, 3, 3)                     # transition intensities, state 3 absorbing
Q[1, 2] <- 0.04
Q[1, 3] <- 0.01
Q[2, 1] <- 0.03
Q[2, 3] <- 0.02

dat <- sim_data(n = 2000, tau = 40, Q = Q)
head(dat$jumps)


#########
### b ###
#########
library(tidyverse)

# All estimators below are right-continuous step functions of t, stored as R
# `stepfun` objects: call them like f(t), and knots(f) gives their jump times.

# Step function starting at `start` that jumps by `increments` at `times`
# (ties are added up). Everything is divided by `scale` at the end.
step_function <- function(times, increments, start = 0, scale = 1) {
  u <- sort(unique(times))
  du <- as.numeric(rowsum(increments, match(times, u)))
  stepfun(u, (start + c(0, cumsum(du))) / scale)
}

# Left limit f(t-) of a right-continuous step function f
left_limit <- function(f) {
  x <- knots(f)
  stepfun(x, c(f(x[1] - 1), f(x)), right = TRUE)
}

# Jump size f(t) - f(t-) of a step function at the times t
jump_size <- function(f, t) f(t) - left_limit(f)(t)


# ---------------------------------------------------------------------------
# b.1  Counting processes
#   N_jk^(n)(t) = 1/n sum_i N^i_jk(t ∧ R^i)
# We only observe jumps before R^i, so this is 1/n times the number of
# observed j -> k jumps up to time t.
# ---------------------------------------------------------------------------
N_n <- function(data, j, k) {
  jump_times <- data$jumps |> filter(from == j, to == k) |> pull(time)
  step_function(jump_times, rep(1, length(jump_times)), scale = data$n)
}

# ---------------------------------------------------------------------------
# b.2  Risk indicators
#   I_j^(n)(t) = 1/n sum_i 1(Z^i_t = j) 1(t < R^i)
# Individual i adds 1/n while in state j and still observed:
#   +1/n when i enters j (at time 0 if Z0 = j, or when jumping into j)
#   -1/n when i leaves j (jumping out of j, or being censored at R^i in j)
# ---------------------------------------------------------------------------
I_n <- function(data, j) {
  # state each individual is in when censored at R^i
  final_state <- rep(data$Z0, data$n)
  last_jump <- data$jumps |> group_by(id) |> slice_tail(n = 1)
  final_state[last_jump$id] <- last_jump$to

  entries  <- data$jumps |> filter(to == j)   |> pull(time)
  exits    <- data$jumps |> filter(from == j) |> pull(time)
  censored <- data$C[final_state == j]

  step_function(
    times      = c(entries, exits, censored),
    increments = c(rep(+1, length(entries)), rep(-1, length(exits)), rep(-1, length(censored))),
    start      = if (data$Z0 == j) data$n else 0,
    scale      = data$n
  )
}

# ---------------------------------------------------------------------------
# b.3  Nelson-Aalen  (Definition 8.1)
#   q_jk^(n)(t) = int_0^t 1 / I_j^(n)(s-) N_jk^(n)(ds)
#               = sum_{s <= t} Delta N_jk^(n)(s) / I_j^(n)(s-)
# with empirical zero-risk contributions set to zero.
# ---------------------------------------------------------------------------
nelson_aalen <- function(N, I) {
  s  <- knots(N)                   # times where N_jk jumps
  dN <- jump_size(N, s)            # Delta N_jk^(n)(s)
  I_left <- left_limit(I)(s)       # I_j^(n)(s-)
  dq <- ifelse(I_left > 0, dN / I_left, 0)
  step_function(s, dq)
}

# ---------------------------------------------------------------------------
# b.4  Aalen-Johansen  (Definition 8.2)
#   p^(n)(0, t) = prod_{(0, t]} (Id + q^(n)(du)),   q_jj^(n) = - sum_{k != j} q_jk^(n)
# q^(n) only jumps at finitely many times u_1 < u_2 < ..., so the product
# integral is the ordinary matrix product
#   p^(n)(0, t) = prod_{u_i <= t} (Id + Delta q^(n)(u_i)).
# `q` is a list of Nelson-Aalen estimators with `from`/`to` saying which
# transition each one is for.
# ---------------------------------------------------------------------------
aalen_johansen_kni <- function(q, from, to, K) {
  u <- sort(unique(unlist(map(q, knots))))   # all jump times of q^(n)
  dq <- map(q, ~ jump_size(.x, u))           # Delta q_jk^(n)(u) for each jk

  P  <- array(NA, c(length(u), K, K))        # P[i, , ]  = p^(n)(0, u_i)
  dQ <- array(NA, c(length(u), K, K))        # dQ[i, , ] = Delta q^(n)(u_i)
  p <- diag(K)
  for (i in seq_along(u)) {
    dq_matrix <- matrix(0, K, K)
    for (m in seq_along(q)) dq_matrix[from[m], to[m]] <- dq[[m]][i]
    diag(dq_matrix) <- -rowSums(dq_matrix)

    p <- p %*% (diag(K) + dq_matrix)
    P[i, , ]  <- p
    dQ[i, , ] <- dq_matrix
  }
  list(time = u, P = P, dQ = dQ)
}


# ---------------------------------------------------------------------------
# Run it on the simulated data
# ---------------------------------------------------------------------------
K <- 3
transitions <- dat$jumps |> distinct(from, to) |> arrange(from, to)  # observed j -> k

N <- map2(transitions$from, transitions$to, ~ N_n(dat, .x, .y))     # b.1
I <- map(1:K, ~ I_n(dat, .x))                                        # b.2
q <- map2(seq_along(N), transitions$from, ~ nelson_aalen(N[[.x]], I[[.y]]))  # b.3
aj <- aalen_johansen_kni(q, transitions$from, transitions$to, K)         # b.4

p_1k <- tibble(time = aj$time,
               p11 = aj$P[, 1, 1], p12 = aj$P[, 1, 2], p13 = aj$P[, 1, 3])
tail(p_1k)


# ---------------------------------------------------------------------------
# Plots
# ---------------------------------------------------------------------------
grid <- seq(0, 40, by = 0.05)

# N_jk^(n)(t) and I_j^(n)(t)
bind_rows(
  tibble(t = grid, value = I[[1]](grid), process = "I_1"),
  tibble(t = grid, value = I[[2]](grid), process = "I_2"),
  tibble(t = grid, value = I[[3]](grid), process = "I_3")
) |>
  ggplot(aes(t, value, colour = process)) +
  geom_step() +
  labs(y = expression(I[j]^(n)(t)), colour = NULL, title = "Risk indicators")

map2(N, paste(transitions$from, "->", transitions$to),
     ~ tibble(t = grid, value = .x(grid), transition = .y)) |>
  bind_rows() |>
  ggplot(aes(t, value, colour = transition)) +
  geom_step() +
  labs(y = expression(N[jk]^(n)(t)), title = "Counting processes")

# Nelson-Aalen vs. true q_jk(t) = mu_jk * t
map2(q, paste(transitions$from, "->", transitions$to),
     ~ tibble(t = grid, value = .x(grid), transition = .y)) |>
  bind_rows() |>
  ggplot(aes(t, value)) +
  geom_step() +
  geom_abline(data = transitions |> mutate(transition = paste(from, "->", to),
                                           slope = Q[cbind(from, to)]),
              aes(slope = slope, intercept = 0), colour = "red", linetype = "dashed") +
  facet_wrap(~ transition) +
  labs(y = expression(q[jk]^(n)(t)), title = "Nelson-Aalen estimates (red: true mu_jk * t)")

# Aalen-Johansen vs. true p(0, t) = exp(G t)
G <- Q
diag(G) <- -rowSums(Q)
true_p <- tibble(time = aj$time) |>
  mutate(p = map(time, ~ as.numeric(Matrix::expm(G * .x)[1, ])),
         p11 = map_dbl(p, 1), p12 = map_dbl(p, 2), p13 = map_dbl(p, 3)) |>
  select(-p)

bind_rows(estimate = p_1k, true = true_p, .id = "type") |>
  pivot_longer(starts_with("p"), names_to = "k", values_to = "prob") |>
  ggplot(aes(time, prob, colour = k, linetype = type)) +
  geom_step(data = ~ filter(.x, type == "estimate")) +
  geom_line(data = ~ filter(.x, type == "true")) +
  labs(y = expression(p[1 * k]^(n)(0, t)), linetype = NULL,
       title = "Aalen-Johansen estimate vs. true transition probabilities")



#########
### c ###
#########

# ---------------------------------------------------------------------------
# Plug-in variance (derivation)
#
# By Theorems 8.5-8.6, sqrt(n) (p^(n)(0, t) - p(0, t)) -> gamma(0, t), with
#   gamma(0, t) = int_0^t p(0, u-) zeta(du) p(u, t),   zeta_jj = - sum_{l != j} zeta_jl.
# Entry (1, k), writing zeta_jj out:
#   gamma_1k(0, t) = sum_j sum_{l != j} int_0^t p_1j(0, u-) [p_lk(u, t) - p_jk(u, t)] zeta_jl(du).
#
# Second-moment identity: the zeta_jl are centred with uncorrelated increments,
# uncorrelated across transitions, and
#   E[zeta_jl(du)^2] = q_jl(du) / p_j^c(u),
# so  E[(int f dzeta_jl)^2] = int f^2 q_jl(du) / p_j^c(u).  Hence
#   sigma^2_1k(t) = sum_j sum_{l != j} int_0^t p_1j(0, u-)^2 [p_lk(u, t) - p_jk(u, t)]^2 q_jl(du) / p_j^c(u).
#
# Plug-in: p -> p^(n), q_jl(du) -> Delta q_jl^(n)(u), p_j^c(u) -> I_j^(n)(u-):
#   sigma^2_hat(t) = sum_{u_i <= t} sum_j sum_{l != j}
#                    p^(n)_1j(0, u_i-)^2 [p^(n)_lk(u_i, t) - p^(n)_jk(u_i, t)]^2 Delta q^(n)_jl(u_i) / I_j^(n)(u_i-)
#
# 95% CI:  p^(n)_1k(0, t) -/+ 1.96 sqrt(sigma^2_hat(t) / n).
# ---------------------------------------------------------------------------

# sigma^2_hat(t) for p_{j0,k}(0, t)
plugin_variance <- function(aj, I, t, k, j0 = 1) {
  K <- dim(aj$P)[2]
  m <- sum(aj$time <= t)                     # jump times u_1, ..., u_m <= t
  if (m == 0) return(0)
  u <- aj$time[1:m]

  # p^(n)(0, u_i-): the row j0 of the product just before u_i
  p_left <- rbind(replace(numeric(K), j0, 1),           # p^(n)(0, u_1-) = Id
                  matrix(aj$P[seq_len(m - 1), j0, ], ncol = K))

  # h[i, ] = p^(n)(u_i, t)[, k] (column k), computed backwards from t:
  #   p^(n)(u_m, t) = Id,   p^(n)(u_{i-1}, t) = (Id + Delta q^(n)(u_i)) p^(n)(u_i, t)
  h <- matrix(0, m, K)
  h[m, k] <- 1
  for (i in rev(seq_len(m - 1))) h[i, ] <- (diag(K) + aj$dQ[i + 1, , ]) %*% h[i + 1, ]

  # I_j^(n)(u_i-)
  I_left <- sapply(I, function(I_j) left_limit(I_j)(u))

  sigma2 <- 0
  for (j in 1:K) for (l in 1:K) if (l != j) {
    contribution <- p_left[, j]^2 * (h[, l] - h[, j])^2 * aj$dQ[1:m, j, l] / I_left[, j]
    sigma2 <- sigma2 + sum(contribution[I_left[, j] > 0])  # zero-risk terms set to 0
  }
  sigma2
}

# Pointwise 95% CIs for p_{1k}(0, t) on a grid of t with positive observed risk
k <- 3
t_grid <- seq(0.5, 39.5, by = 0.5)
t_grid <- t_grid[map_dbl(t_grid, \(t) sum(map_dbl(I, \(I_j) I_j(t)))) > 0]

ci_plugin <- tibble(t = t_grid) |>
  mutate(estimate = map_dbl(t, \(t) { m <- sum(aj$time <= t); if (m == 0) 0 else aj$P[m, 1, k] }),
         sigma2   = map_dbl(t, \(t) plugin_variance(aj, I, t, k)),
         se       = sqrt(sigma2 / dat$n),
         lower    = estimate - 1.96 * se,
         upper    = estimate + 1.96 * se,
         true     = map_dbl(t, \(t) Matrix::expm(G * t)[1, k]))

ci_plugin |>
  ggplot(aes(t)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.25) +
  geom_step(aes(y = estimate)) +
  geom_line(aes(y = true), colour = "red", linetype = "dashed") +
  labs(y = bquote(p[1 * .(k)](0, t)),
       title = "Aalen-Johansen estimate with plug-in 95% pointwise CI (red: truth)")


#########
### d ###
#########

# ---------------------------------------------------------------------------
# Nonparametric bootstrap: resample the n paths (Z^i, R^i) with replacement,
# recompute p^(n)_1k(0, t) on each bootstrap sample, and take the pointwise
# 2.5% and 97.5% quantiles (percentile intervals).
# ---------------------------------------------------------------------------

# Bootstrap sample from the paths with ids `ids`. A path drawn twice becomes two
# individuals, so it gets a new id `new_id` = position in the draw.
resample_paths <- function(data, ids) {
  jumps <- tibble(new_id = seq_along(ids), id = ids) |>
    inner_join(data$jumps, by = "id", relationship = "many-to-many") |>
    transmute(id = new_id, time, from, to) |>
    arrange(id, time)
  list(jumps = jumps, C = data$C[ids], Z0 = data$Z0, n = length(ids))
}

# b.1-b.4 in one go: p^(n)_1k(0, t) evaluated at the times t_grid
estimate_p1k <- function(data, t_grid, k, K = 3) {
  transitions <- data$jumps |> distinct(from, to) |> arrange(from, to)
  N  <- map2(transitions$from, transitions$to, ~ N_n(data, .x, .y))
  I  <- map(1:K, ~ I_n(data, .x))
  q  <- map2(seq_along(N), transitions$from, ~ nelson_aalen(N[[.x]], I[[.y]]))
  aj <- aalen_johansen_kni(q, transitions$from, transitions$to, K)

  m <- findInterval(t_grid, aj$time)        # index of the last jump time <= t
  ifelse(m == 0, 0, aj$P[pmax(m, 1), 1, k])  # p^(n)(0, t) = Id before the first jump
}

B <- 200
p_boot <- matrix(NA, B, length(t_grid))     # row b = bootstrap replicate p^(n,b)_1k(0, t_grid)

set.seed(2027)
for (b in 1:B) {
  ids_boot <- sample(1:dat$n, dat$n, replace = TRUE)   # resample all n paths
  p_boot[b, ] <- estimate_p1k(resample_paths(dat, ids_boot), t_grid, k)
}

ci_boot <- tibble(t        = t_grid,
                  estimate = estimate_p1k(dat, t_grid, k),
                  se       = apply(p_boot, 2, sd),
                  lower    = apply(p_boot, 2, quantile, probs = 0.025),
                  upper    = apply(p_boot, 2, quantile, probs = 0.975),
                  true     = ci_plugin$true)

# ---------------------------------------------------------------------------
# Compare plug-in and bootstrap intervals
# ---------------------------------------------------------------------------
bind_rows(`plug-in` = ci_plugin, bootstrap = ci_boot, .id = "method") |>
  ggplot(aes(t)) +
  geom_ribbon(aes(ymin = lower, ymax = upper, fill = method), alpha = 0.25) +
  geom_step(aes(y = estimate)) +
  geom_line(aes(y = true), colour = "red", linetype = "dashed") +
  labs(y = bquote(p[1 * .(k)](0, t)), fill = NULL,
       title = "Pointwise 95% CIs: plug-in vs. bootstrap (red: truth)")

tibble(t          = t_grid,
       se_plugin  = ci_plugin$se,
       se_boot    = ci_boot$se,
       width_plugin = ci_plugin$upper - ci_plugin$lower,
       width_boot   = ci_boot$upper - ci_boot$lower) |>
  filter(t %in% c(5, 10, 20, 30, 35, 38))


#########
### e ###
#########

# ---------------------------------------------------------------------------
# Validate against the R package AalenJohansen (Bladt and Furrer, 2023).
# install.packages("AalenJohansen")
#
# The package wants one list per individual with
#   times  = c(0, jump times, R^i)
#   states = c(Z0, states jumped to, last state repeated)
# i.e. censoring at R^i is coded as a "jump" to the state one is already in.
# ---------------------------------------------------------------------------
library(AalenJohansen)

to_package_format <- function(data) {
  jumps_by_id <- split(data$jumps, factor(data$jumps$id, levels = 1:data$n))
  map(1:data$n, function(i) {
    ji <- jumps_by_id[[i]]
    states <- c(data$Z0, ji$to)
    list(times  = c(0, ji$time, data$C[i]),
         states = c(states, tail(states, 1)))
  })
}

fit_package <- AalenJohansen::aalen_johansen(to_package_format(dat))
# fit_package$t         : time points (0, all jump and censoring times, sorted)
# fit_package$p[[i]]    : (p_11, p_12, p_13)(0, t_i)              (Aalen-Johansen)
# fit_package$Lambda[[i]]: matrix of cumulative hazards at t_i     (Nelson-Aalen)

# Evaluate the package's step functions at our grid
at_grid <- findInterval(t_grid, fit_package$t)   # last package time point <= t

comparison <- tibble(
  t        = t_grid,
  # Aalen-Johansen p_1k(0, t)
  ours_p   = estimate_p1k(dat, t_grid, k),
  pkg_p    = map_dbl(at_grid, \(i) fit_package$p[[i]][k]),
  # Nelson-Aalen q_12(t)
  ours_q12 = q[[which(transitions$from == 1 & transitions$to == 2)]](t_grid),
  pkg_q12  = map_dbl(at_grid, \(i) fit_package$Lambda[[i]][1, 2])
)

comparison |> filter(t %in% c(5, 10, 20, 30, 38))

cat("max |difference| Aalen-Johansen p_1", k, ": ",
    max(abs(comparison$ours_p - comparison$pkg_p)), "\n", sep = "")
cat("max |difference| Nelson-Aalen  q_12: ",
    max(abs(comparison$ours_q12 - comparison$pkg_q12)), "\n", sep = "")

comparison |>
  ggplot(aes(t)) +
  geom_step(aes(y = ours_p, colour = "our implementation"), linewidth = 1.5) +
  geom_step(aes(y = pkg_p, colour = "AalenJohansen package"), linetype = "dashed") +
  labs(y = bquote(p[1 * .(k)]^(n)(0, t)), colour = NULL,
       title = "Our Aalen-Johansen estimator vs. the AalenJohansen package")

# ---------------------------------------------------------------------------
# The differences are small (~1e-4 for p_13) but not rounding errors.
# Cause: the package (v1.0) removes a censored individual from the risk set
# at the NEXT event time after R^i instead of at R^i. Two-person example:
#   A censored in state 1 at t = 1,  B jumps 1 -> 2 at t = 2.
# Correct (Definition 8.1): I_1(2-) = 1/2, Delta N_12(2) = 1/2, so q_12(2) = 1.
# ---------------------------------------------------------------------------
toy <- list(list(times = c(0, 1),    states = c(1, 1)),
            list(times = c(0, 2, 3), states = c(1, 2, 2)))
AalenJohansen::aalen_johansen(toy)$Lambda[[3]][1, 2]   # package gives 0.5, the correct value is 1

# Mimic that lag in our implementation: move each R^i to the next event time.
# Then the two agree up to floating point, so the only difference is the lag.
all_event_times <- sort(c(dat$jumps$time, dat$C))
dat_lagged <- dat
dat_lagged$C <- all_event_times[pmin(findInterval(dat$C, all_event_times) + 1,
                                     length(all_event_times))]
max(abs(estimate_p1k(dat_lagged, t_grid, k) - comparison$pkg_p))   # ~ 1e-14
