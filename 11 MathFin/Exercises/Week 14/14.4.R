#########################
######### 14.4 ##########
#########################
library(tidyverse)

sim_black_scholes <- function(
  NSim,
  seed,
  S0 = 100,
  T = 1,
  nGrid = 10000,
  mu = 0.05,
  sigma = 0.2
){
  set.seed(seed)
  times <- seq(0,T, length.out = nGrid + 1)

  drift_factors <- exp((mu - sigma^2/2)*times)

  Z <- matrix(
    rnorm(nGrid*NSim, mean = 0, sd = 1),
    nrow = NSim, ncol = nGrid
  )
  Z <- cbind(rep(0, NSim), Z)

  random_term <- exp(sigma * sqrt(T/nGrid) * t(apply(Z, 1, cumsum))) # cumulative sum of Zs gives a discrete BM
  colnames(random_term) <- times
  rownames(random_term) <- 1:NSim

  return(
    S0*t(t(random_term)*drift_factors)
  )
}

#########
### a ###
#########

doubling_strategy <- function(
  sims,
  a = 2,
  N = 5,
  r = 0.00
){
  ncols <- ncol(sims)
  nsims <- nrow(sims)

  times <- colnames(sims) |> as.numeric()   # times are stored as column names

  # -- Value of bank account --
  bank_account <- exp(r*times)

  # -- Number of shares --
  hs <- matrix(NA_real_, nrow = nsims, ncol = ncols)

  # -- Number of bank account --
  hb <- matrix(NA_real_, nrow = nsims, ncol = ncols)

  # -- Portfolio value --
  V <- matrix(NA_real_, nrow = nsims, ncol = ncols)

  # -- Completed trades so far --
  trades <- matrix(NA_real_, nrow = nsims, ncol = ncols)

  # -- Initial values: 1 share, financed by borrowing => V_0 = 0 --
  hs[, 1] <- 1
  hb[, 1] <- -sims[, 1] / bank_account[1]
  V[, 1]  <- 0
  trades[, 1] <- 0

  entry  <- sims[, 1]              # stock price at start of current trade
  active <- rep(TRUE, nsims)       # strategy still running?
  stop_idx <- rep(ncols, nsims)    # index of the time the strategy stops
  n_loss <- rep(0, nsims)          # number of losing trades
  won <- rep(FALSE, nsims)         # terminated with a winning trade?

  for (j in 2:ncols){
    S <- sims[, j]

    # Self-financing: value moves with the holdings chosen at t_{j-1}
    V[, j] <- hs[, j-1] * S + hb[, j-1] * bank_account[j]

    # Default: keep the position unchanged
    hs[, j] <- hs[, j-1]
    trades[, j] <- trades[, j-1]

    win  <- active & (S >= entry + a)
    loss <- active & (S <= entry - a) & !win

    trades[win | loss, j] <- trades[win | loss, j] + 1
    n_loss[loss] <- n_loss[loss] + 1
    won[win] <- TRUE

    # Losing trade: double the position and start a new trade at the current price
    hs[loss, j] <- 2 * hs[loss, j-1]
    entry[loss] <- S[loss]

    # Stop on a win, after N completed trades, or at T (liquidate the stock)
    done <- win | (active & trades[, j] >= N)
    if (j == ncols) done <- done | active
    hs[done, j] <- 0
    stop_idx[done] <- j
    active[done] <- FALSE

    # Rebalancing is financed by the bank account, so V is unchanged
    hb[, j] <- (V[, j] - hs[, j] * S) / bank_account[j]
  }

  list(
    times = times, S = sims, V = V, hs = hs, hb = hb,
    trades = trades, stop_idx = stop_idx, n_loss = n_loss, won = won,
    VT = V[, ncols]
  )
}

# Plot stock, portfolio value and holding over the active trading window
plot_path <- function(res, i = 1, a = 2) {
  idx <- 1:res$stop_idx[i]
  # holding *during* (t_{j-1}, t_j]: use hs lagged one step so the step plot is honest
  holding <- c(res$hs[i, 1], res$hs[i, idx[-length(idx)]])

  tibble(
    t = res$times[idx],
    `Stock price S` = res$S[i, idx],
    `Portfolio value V` = res$V[i, idx],
    `Shares held` = holding
  ) |>
    pivot_longer(-t, names_to = "series", values_to = "value") |>
    mutate(series = factor(series, levels = c("Stock price S", "Portfolio value V", "Shares held"))) |>
    ggplot(aes(t, value)) +
    geom_step(colour = "steelblue") +
    facet_wrap(~series, ncol = 1, scales = "free_y") +
    labs(
      x = "t",
      y = NULL,
      title = sprintf("Doubling strategy, path %d (a = %g)", i, a),
      subtitle = sprintf("Losing trades: %d,  V_T = %.3f", res$n_loss[i], res$VT[i])
    ) +
    theme_minimal()
}

# i)
sim1 <- sim_black_scholes(NSim = 1, seed = 1)
res1 <- doubling_strategy(sim1, a = 2, N = 5)

res1$VT          # terminal portfolio value (approx +2 on a win, up to the discretisation overshoot)
plot_path(res1, i = 1)

# ii)
sims <- sim_black_scholes(NSim = 200, seed = 2)
res  <- doubling_strategy(sims, a = 2, N = 5)

losses <- res$n_loss
table(losses)

# Pick the first path with at least two consecutive losing trades
i2 <- which(losses >= 2)[1]
plot_path(res, i = i2)

# Distribution of V_T across paths: mostly ~ +2, occasionally ~ -2*(2^N - 1) = -62
summary(res$VT)
table(round(res$VT))



#########
### b ###
#########

# Common Brownian increments: one set of 1,000 paths reused for every N
sims_b <- sim_black_scholes(N = 1000, seed = 3)
Ns <- c(5, 10, 15)

res_b <- lapply(Ns, function(N) {
  res <- doubling_strategy(sims_b, a = 2, N = N)
  tibble(
    N = N,
    path = seq_len(nrow(sims_b)),
    won = res$won,
    VT = res$VT,
    max_shares = apply(res$hs, 1, max)
  )
}) |> bind_rows()
rm(sims_b)

# i) + ii) probability of a win, and summary statistics of V_T
res_b |>
  group_by(N) |>
  summarise(
    p_win = mean(won),
    se_p_win = sqrt(p_win * (1 - p_win) / n()),
    mean_VT = mean(VT),
    sd_VT = sd(VT),
    min_VT = min(VT)
  )

res_b |>
  filter(N %in% c(5, 15)) |>
  ggplot(aes(VT)) +
  geom_histogram(bins = 60, fill = "steelblue") +
  facet_wrap(~N, ncol = 1, scales = "free_y", labeller = label_both) +
  labs(x = expression(V[T]), y = "Count", title = "Terminal portfolio value of the doubling strategy") +
  theme_minimal()

# iii) maximum number of shares held
res_b |>
  group_by(N) |>
  summarise(
    mean_max = mean(max_shares),
    median_max = median(max_shares),
    q99_max = quantile(max_shares, 0.99),
    max_max = max(max_shares)
  )

res_b |> count(N, max_shares) |> pivot_wider(names_from = N, values_from = n, values_fill = 0)


#########
### c ###
#########

# i) Why a winning trade recovers previous losses
#   Trade k holds 2^(k-1) shares and ends at exactly +/- a (continuous monitoring, r = 0).
#   After n losing trades the cumulative loss is a(1 + 2 + ... + 2^(n-1)) = a(2^n - 1).
#   Trade n+1 holds 2^n shares, so a win gains a * 2^n, giving
#     V = a * 2^n - a(2^n - 1) = a > 0,
#   regardless of how many losses came before. (In the simulation V_T is only
#   approximately a = 2, because prices are checked on a grid and can overshoot +/- a.)

# ii) Losses and positions as N increases
#   - Positions grow exponentially: the k-th trade needs 2^(k-1) shares, so the largest
#     position is 2^(N-1) (simulation: max 16, 512, 8192 for N = 5, 10, 15).
#   - The worst-case loss a(2^N - 1) grows exponentially (simulated min V_T = -2121 for N = 10).
#   - Under Q (r = 0), S is a martingale, so optional stopping at the exit of
#     (S0 - a, S0 + a) gives P(up) = 1/2: each trade is a fair coin flip
#     (under P with mu = 0.05 the up-probability is only slightly higher).
#   - Ignoring T: P(win) = 1 - 2^(-N) -> 1, but
#       E_Q[V_T] = (1 - 2^(-N)) a - 2^(-N) a (2^N - 1) = 0.
#     The probability of losing shrinks at the same rate as the size of the loss grows.
#   - Letting N -> infinity removes the losing outcome only by allowing unbounded
#     positions and unbounded borrowing.

# iii) No contradiction with absence of arbitrage
#   An arbitrage needs V_0 = 0, V_T >= 0 a.s. and P(V_T > 0) > 0. Black-Scholes has an
#   equivalent martingale measure Q. If V_t >= -c for all t (admissibility), the discounted
#   value is a Q-local martingale bounded below, hence (Fatou) a supermartingale, so
#   E_Q[V_T] <= V_0 = 0. Together with V_T >= 0 this forces V_T = 0 a.s.: no admissible
#   strategy is an arbitrage.
#   - Finite N: the value is bounded below by -a(2^N - 1), so the strategy is admissible,
#     but P(V_T < 0) > 0 (all N trades lose, or T arrives during a losing trade). The
#     simulation shows negative minima of V_T for every N. P_hat(win) = 1 for N = 15 is a
#     sampling effect: 15 straight losses have probability about 2^(-15) = 3e-5.
#   - Unlimited doubling (possibly speeding up trades so infinitely many fit before T)
#     would give V_T >= a a.s., but the running loss a(2^n - 1) before the winning trade is
#     unbounded, so V is not bounded below. Without a lower bound the local martingale need
#     not be a supermartingale, so E_Q[V_T] = a > 0 = V_0 is possible. Admissibility rules
#     out exactly these doubling strategies.
#   - A slightly positive sample mean of V_T under P (mu > 0) is a risk premium, not an
#     arbitrage, since losses still occur with positive probability.
