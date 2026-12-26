# Solutions to practical exercises week 13 StatIns

# Practical exercise 1

## (a)

mu12 <- 0.04
mu13 <- 0.01
mu21 <- 0.03
mu23 <- 0.02

n <- 10^4

sim_homogeneous_path <- function(R) {
  # start in state 1 at time 0
  current_state <- 1L
  current_time <- 0
  times <- c(0)
  states <- c(1L)
  
  # as long as the process has not been absorbed, keep drawing jumps
  while(current_state != 3L) {
    # same waiting time distribution in states 1 and 2
    current_time <- current_time + rexp(1, 0.05)
    
    # if current time surpasses the censoring time R, break
    if (current_time > R) {
      break
    }
    
    # determine next state
    if (current_state == 1L) {
      current_state <- sample(c(2L, 3L), 1, prob = c(4/5, 1/5))
    } else if (current_state == 2L) {
      current_state <- sample(c(1L, 3L), 1, prob = c(3/5, 2/5))
    }
    times <- c(times, current_time)
    states <- c(states, current_state)
  }
  
  # if not absorbed, the process is censored
  if (current_state != 3L) {
    times <- c(times, R)
    states <- c(states, current_state)
  }
  
  list(times = times, states = states)
}

tau <- 80
set.seed(2026)
R <- runif(n, 0, tau)
sim <- lapply(R, sim_homogeneous_path)
head(sim)

# degree of censoring (0.604)
sum(R == unlist(lapply(sim, FUN = function(z){tail(z$times, 1)}))) / n

## (b)

build_sojourns <- function(paths) {
  m <- lengths(lapply(paths, function(z) z$times))
  times <- unlist(lapply(paths, function(z) z$times))
  states <- unlist(lapply(paths, function(z) z$states))
  
  # every entry except the last one of each path starts a sojourn
  start <- rep(TRUE, length(times))
  start[cumsum(m)] <- FALSE
  idx <- which(start)
  data.frame(id    = rep(seq_along(paths), m)[idx],
             from  = states[idx],
             to    = states[idx + 1],
             entry = times[idx],
             exit  = times[idx + 1],
             jump  = states[idx + 1] != states[idx]) # jump = FALSE indicates censoring
}

# just to see how the data is formatted
head(build_sojourns(sim))

estimate_markov <- function(paths, J = 3) {
  n  <- length(paths)
  so <- build_sojourns(paths)
  
  # observed jump times s_1 < s_2 < ... (all transitions in the sample)
  jumps <- so[so$jump, ]
  s     <- sort(unique(jumps$exit))
  Tn    <- length(s)
  r     <- match(jumps$exit, s)
  
  # Delta N_jk^(n)(s_r) = (1/n) * #{i : i jumps j -> k at s_r}, stored as a Tn x J x J array
  lin <- r + Tn * (jumps$from - 1) + Tn * J * (jumps$to - 1)
  dN  <- array(tabulate(lin, nbins = Tn * J * J) / n, dim = c(Tn, J, J))
  
  # I_j^(n)(s_r-) = (1/n) * #{i : Z^i_{s_r-} = j, s_r <= R^i}
  #               = (1/n) * #{sojourns in j with entry < s_r <= exit}
  #               = (1/n) * (#{entry < s_r} - #{exit < s_r})
  I <- sapply(1:J, function(j) {
    entry <- sort(so$entry[so$from == j])
    exit  <- sort(so$exit[so$from == j])
    (findInterval(s, entry, left.open = TRUE) - findInterval(s, exit, left.open = TRUE)) / n
  })
  
  # Nelson–Aalen increments: Delta q_jk(s_r) = Delta N_jk(s_r) / I_j(s_r-),
  # with zero-risk contributions set to zero
  dq <- dN
  for (j in 1:J) {
    tmp <- dN[, j, ] / I[, j]
    tmp[I[, j] == 0, ] <- 0     # by convention, set dq to zero when number at risk is zero
    dq[, j, ] <- tmp
  }
  
  # cumulative versions (prepend time 0, where everything is zero)
  N <- apply(dN, c(2, 3), cumsum)
  q <- apply(dq, c(2, 3), cumsum)
  add_zero <- function(A) { B <- array(0, dim(A) + c(1, 0, 0)); B[-1, , ] <- A; B }
  
  # Aalen–Johansen: p(0, s_{r+1}) = p(0, s_r) (Id + Delta q(s_{r+1})), with q_jj = -sum_k q_jk.
  # Since Z_0 = 1 we only need the first row, p_1k(0, t).
  p1 <- matrix(NA, Tn + 1, J)
  p1[1, ] <- P <- c(1, rep(0, J - 1))
  # use the recursive formula for the product integral as in the book
  for (k in 1:Tn) {
    dQ <- dq[k, , ]
    diag(dQ) <- -rowSums(dQ)
    P <- P %*% (diag(J) + dQ)
    p1[k + 1, ] <- P
  }
  
  list(t  = c(0, s),     # time 0 and all observed jump times
       N  = add_zero(N), # N[r, j, k]  = N_jk^(n)(t_r)
       I  = I,           # I[r, j]     = I_j^(n)(s_r-), at the jump times s_r = t[r + 1]
       q  = add_zero(q), # q[r, j, k]  = Nelson–Aalen estimator of q_jk at t_r
       p1 = p1)          # p1[r, k]    = Aalen–Johansen estimator of p_1k(0, t_r)
}

# all estimators are right-continuous step functions; evaluate them at arbitrary times
step_index <- function(est, t) findInterval(t, est$t)

# now estimate
est <- estimate_markov(sim)

est$t         # event times
est$q[, 1, 2] # Nelson-Aalen estimator for 1 -> 2
est$p1        # occupation probabilites

time_grid <- c(5, 10, 20, 30)
idx <- step_index(est, time_grid)
est$q[idx, 1, 2]   # Nelson–Aalen for 1 -> 2
0.04 * time_grid   # sanity check: the estimator should be close to 0.04 * t
est$p1[idx, ]      # Aalen–Johansen estimates of p_11, p_12, p_13 at the grid

est <- estimate_markov(sim)
J   <- 3
k   <- 3          # target state

# true p_1k(0, t) = [exp(tQ)]_{1k}, for comparison
Q <- matrix(c(-(mu12 + mu13), mu12, mu13, mu21, -(mu21 + mu23), mu23, 0, 0, 0), J, J, byrow = TRUE)
eQ <- eigen(Q)
p_true <- function(t) sapply(t, function(u) Re(eQ$vectors %*% diag(exp(eQ$values * u)) %*% solve(eQ$vectors))[1, ])

# observable interior times with positive observed risk: some path is still
# under observation in a transient state (1 or 2)
so <- build_sojourns(sim)
t_max <- max(so$exit[so$from %in% c(1, 2) & !so$jump])
time_grid <- seq(0.5, floor(t_max) - 0.5, by = 0.5)

## (c)

##
## Linearising the product integral, sqrt(n)(p^(n)(0,t) - p(0,t)) is approximately
##   gamma(0, t) = int_0^t p(0, u-) dzeta(u) p(u, t),
## where zeta_jl(u) = int_0^u dU_jl / p^c_j(s-) and zeta_jj = -sum_l zeta_jl.
## Different transitions never jump together, so the martingales U_jl are
## orthogonal, and by the martingale second-moment identity (Corollary 8.2,
## Prop. 8.4) Var(dzeta_jl(u)) = q_jl(du) / p^c_j(u-). Hence
##
##   Var(gamma_1k(0, t)) = sum_{j != l} int_0^t p_1j(0, u-)^2
##                           (p_lk(u, t) - p_jk(u, t))^2  q_jl(du) / p^c_j(u-).
##
## Plug in the Nelson–Aalen and Aalen–Johansen estimators, q_jl(du)/p^c_j(u-) ->
## Delta N_jl(u) / I_j(u-)^2, and divide by n:
##
##   Var-hat(p_1k^(n)(0, t)) = (1/n) sum_{s_r <= t} p_1j(0, s_r-)^2
##            (p_lk(s_r, t) - p_jk(s_r, t))^2  Delta N_jl(s_r) / I_j(s_r-)^2.
##
## Computing p(s_r, t) for every pair (s_r, t) is expensive, so we use the
## equivalent forward recursion for the whole row vector gamma_1.(0, t):
##   gamma(s_{r+1}) = gamma(s_r) A_{r+1} + p_1.(0, s_r) Delta zeta(s_{r+1}),
##   A_{r+1} = Id + Delta q(s_{r+1}),
## whose covariance matrix Sigma satisfies (orthogonal increments)
##   Sigma_{r+1} = t(A_{r+1}) Sigma_r A_{r+1}
##                 + p_1j(0, s_r)^2 Delta N_jl / (n I_j^2) (e_l - e_j)(e_l - e_j)^T.
## Unrolling this recursion gives exactly the sum above.

plugin_variance <- function(est, n) {
  Tn <- length(est$t) - 1
  dN <- est$N[-1, , , drop = FALSE] - est$N[-(Tn + 1), , , drop = FALSE]
  dq <- est$q[-1, , , drop = FALSE] - est$q[-(Tn + 1), , , drop = FALSE]
  J  <- dim(dN)[2]
  Id <- diag(J)
  Sigma <- matrix(0, J, J)
  V <- matrix(0, Tn + 1, J)            # V[r, ] = Var-hat(p_1.(0, t_r)), diagonal of Sigma
  for (r in 1:Tn) {
    dQ <- dq[r, , ]
    diag(dQ) <- -rowSums(dQ)
    A <- Id + dQ
    Sigma <- t(A) %*% Sigma %*% A
    p_prev <- est$p1[r, ]              # p_1.(0, s_r-)
    for (jl in which(dN[r, , ] > 0)) { # transitions j -> l occurring at s_r
      j <- (jl - 1) %% J + 1
      l <- (jl - 1) %/% J + 1
      e <- Id[l, ] - Id[j, ]
      Sigma <- Sigma + p_prev[j]^2 * dN[r, j, l] / (n * est$I[r, j]^2) * outer(e, e)
    }
    V[r + 1, ] <- diag(Sigma)
  }
  V
}

V   <- plugin_variance(est, n)
idx <- step_index(est, time_grid)

plugin_ci <- tibble(t     = time_grid,
                    est   = est$p1[idx, k],
                    se    = sqrt(V[idx, k]),
                    lower = est - qnorm(0.975) * se,
                    upper = est + qnorm(0.975) * se)

## (d)

prepare_bootstrap <- function(so, J = 3) {
  # first order the jumps by time (exit)
  jumps <- so[so$jump, ]
  jumps <- jumps[order(jumps$exit), ]
  
  by_state <- lapply(1:J, function(j) {
    sj <- so[so$from == j, ]
    oe <- order(sj$entry)
    ox <- order(sj$exit)
    list(id_e = sj$id[oe], id_x = sj$id[ox],
         # counts of entries / exits strictly before each jump time
         ke = findInterval(jumps$exit, sj$entry[oe], left.open = TRUE),
         kx = findInterval(jumps$exit, sj$exit[ox],  left.open = TRUE))
  })
  list(jumps = jumps, by_state = by_state, J = J)
}

aj_weighted <- function(prep, w, time_grid) {
  jumps <- prep$jumps
  J <- prep$J
  # weighted number at risk Y_j(s_r-) = sum of weights of sojourns in j with entry < s_r <= exit
  Y <- matrix(0, nrow(jumps), J)
  for (j in 1:J) {
    b  <- prep$by_state[[j]]
    ce <- c(0, cumsum(w[b$id_e]))
    cx <- c(0, cumsum(w[b$id_x]))
    Y[, j] <- ce[b$ke + 1] - cx[b$kx + 1]
  }
  from <- jumps$from
  to <- jumps$to
  wj   <- w[jumps$id]
  dq   <- ifelse(wj > 0, wj / Y[cbind(seq_along(from), from)], 0)
  # one transition per jump time, so p (Id + Delta q) moves mass from `from` to `to`
  p <- c(1, rep(0, J - 1))
  g <- findInterval(time_grid, jumps$exit)   # number of jumps up to each grid time
  out <- matrix(NA, length(time_grid), J)
  out[g == 0, ] <- rep(p, each = sum(g == 0))
  gi <- 1
  while (gi <= length(g) && g[gi] == 0) gi <- gi + 1
  for (r in seq_along(from)) {
    m <- p[from[r]] * dq[r]
    p[from[r]] <- p[from[r]] - m
    p[to[r]]   <- p[to[r]] + m
    while (gi <= length(g) && g[gi] == r) { out[gi, ] <- p; gi <- gi + 1 }
  }
  out
}

prep <- prepare_bootstrap(so)

# sanity check: unit weights reproduce the estimator from (b)
max(abs(aj_weighted(prep, rep(1, n), time_grid) - est$p1[idx, ]))

B <- 500
set.seed(2026)
boot <- sapply(1:B, function(b) {
  w <- tabulate(sample.int(n, n, replace = TRUE), nbins = n)
  aj_weighted(prep, w, time_grid)[, k]
})                                           # length(time_grid) x B

boot_ci <- tibble(t = time_grid,
                  est = est$p1[idx, k],
                  se_boot = apply(boot, 1, sd),
                  q_lo = apply(boot, 1, quantile, 0.025),
                  q_hi = apply(boot, 1, quantile, 0.975),
                  # percentile interval
                  perc_lower  = q_lo,
                  perc_upper  = q_hi,
                  # basic (pivot) interval: uses that sqrt(n)(p* - p^(n)) mimics
                  # sqrt(n)(p^(n) - p), Theorem 8.8
                  basic_lower = 2 * est - q_hi,
                  basic_upper = 2 * est - q_lo)


# comparison
comparison <- plugin_ci %>%
  select(t, est, se_plugin = se, plugin_lower = lower, plugin_upper = upper) %>%
  left_join(select(boot_ci, t, se_boot, perc_lower, perc_upper, basic_lower, basic_upper),
            by = "t") %>%
  mutate(true = p_true(t)[k, ],
         se_ratio = se_boot / se_plugin)

comparison %>% filter(t %in% c(5, 10, 20, 30, 35)) %>% print(width = Inf)
summary(comparison$se_ratio)

bands <- bind_rows(
  transmute(comparison, t, lower = plugin_lower, upper = plugin_upper, method = "Plug-in"),
  transmute(comparison, t, lower = perc_lower,   upper = perc_upper,   method = "Bootstrap (percentile)")
)

ggplot() +
  geom_ribbon(data = bands, aes(x = t, ymin = lower, ymax = upper, fill = method), alpha = 0.3) +
  geom_line(data = comparison, aes(x = t, y = est,  colour = "Aalen-Johansen")) +
  geom_line(data = comparison, aes(x = t, y = true, colour = "True"), linetype = "dashed") +
  scale_colour_manual(values = c("Aalen-Johansen" = "black", "True" = "red")) +
  scale_fill_manual(values = c("Plug-in" = "steelblue", "Bootstrap (percentile)" = "orange")) +
  theme_bw() +
  labs(x = "t", y = bquote(p[1*.(k)](0, t)), colour = NULL, fill = "95% CI")

# the intervals are very close, so the width is easier to compare directly
ggplot(comparison, aes(x = t)) +
  geom_line(aes(y = se_plugin, colour = "Plug-in")) +
  geom_line(aes(y = se_boot,   colour = "Bootstrap")) +
  theme_bw() +
  labs(x = "t", y = "Standard error", colour = NULL)

## (e)

library(AalenJohansen)

jump_rate <- function(i, t, u){
  if(i == 1 || i == 2) {
    0.05
  } 
  else {
    0
  }
}

mark_dist <- function(i, t, v){
  if(i == 1) {
    c(0, 4/5, 1/5)
  } 
  else if(i == 2) {
    c(3/5, 0, 2/5)
  } 
  else {
    0
  }
}

set.seed(2026)
R <- runif(n, 0, tau)
sim <- list()
for (i in 1:n) {
  sim[[i]] <- sim_path(1, 
                       rates = jump_rate, 
                       dists = mark_dist, 
                       tn    = R[i],
                       bs    = c(0.05, 0.05, 0))
}

head(sim)
fit <- aalen_johansen(sim)

# true values: q_jl(t) = mu_jl * t and p_1k(0, t) = [exp(tQ)]_1k
Q <- matrix(c(-(mu12 + mu13), mu12,  mu13, mu21, -(mu21 + mu23), mu23, 0, 0, 0), 3, 3, byrow = TRUE)
eQ <- eigen(Q)
p_true <- function(t) sapply(t, function(u) Re(eQ$vectors %*% diag(exp(eQ$values * u)) %*% solve(eQ$vectors))[1, ])

# fit both estimators to the SAME data
fit <- aalen_johansen(sim)      # from AalenJohansen
est <- estimate_markov(sim)     # our implementation from (b)

# evaluate everything on a common grid (all estimators are right-continuous step functions)
time_grid <- seq(0, floor(max(R)), by = 0.25)
i_own <- findInterval(time_grid, est$t)
i_pkg <- findInterval(time_grid, fit$t)

transitions <- tibble(j = c(1, 1, 2, 2), l = c(2, 3, 1, 3))

na_df <- pmap_dfr(transitions, function(j, l) {
  tibble(t       = time_grid,
         name    = paste0("q[", j, l, "]"),
         Own     = est$q[i_own, j, l],
         Package = sapply(fit$Lambda[i_pkg], function(M) M[j, l]),
         True    = Q[j, l] * time_grid)
})

aj_df <- map_dfr(1:3, function(k) {
  tibble(t       = time_grid,
         name    = paste0("p[1", k, "]"),
         Own     = est$p1[i_own, k],
         Package = sapply(fit$p[i_pkg], function(p) p[k]),
         True    = p_true(time_grid)[k, ])
})

# numerical agreement
bind_rows(na_df, aj_df) %>%
  group_by(name) %>%
  summarise(max_diff_own_vs_package = max(abs(Own - Package)),
            max_diff_own_vs_true    = max(abs(Own - True)))

# plots: own and package estimates on top of each other, true values dashed
plot_compare <- function(df, ylab) {
  df %>%
    pivot_longer(c(Own, Package, True), names_to = "estimator") %>%
    ggplot(aes(x = t, y = value, colour = estimator, linetype = estimator)) +
    geom_line() +
    facet_wrap(~ name, scales = "free_y", labeller = label_parsed) +
    scale_colour_manual(values = c(Own = "black", Package = "orange", True = "red")) +
    scale_linetype_manual(values = c(Own = "solid", Package = "dashed", True = "dotted")) +
    theme_bw() +
    labs(x = "t", y = ylab, colour = NULL, linetype = NULL)
}

plot_compare(na_df, "Nelson-Aalen estimator")
plot_compare(aj_df, "Aalen-Johansen estimator")

# the differences are tiny, so plot them directly
bind_rows(na_df, aj_df) %>%
  ggplot(aes(x = t, y = Own - Package)) +
  geom_line() +
  facet_wrap(~ name, scales = "free_y", labeller = label_parsed) +
  theme_bw() +
  labs(x = "t", y = "Own minus package")

# Practical exercise 3

## (a)

library(AalenJohansen)

jump_rate <- function(i, t, u){
  if(i == 1) {
    0.05 + 0.001 * t
  } 
  else if(i == 2) {
    0.05 + 0.0005 * t
  }
  else {
    0
  }
}

mark_dist <- function(i, t, v){
  if(i == 1) {
    c(0, (0.04 + 0.001 * t)/(0.05 + 0.001 * t), 0.01/(0.05 + 0.001 * t))
  } 
  else if(i == 2) {
    c(0.03/(0.05 + 0.0005 * t), 0, (0.02 + 0.0005 * t)/(0.05 + 0.0005 * t))
  } 
  else {
    0
  }
}

set.seed(2026)
n <- 30000
c <- runif(n, 10, 40)
markov_sim <- list()

for(i in 1:n){
  markov_sim[[i]] <- sim_path(1, 
                              rates = jump_rate, 
                              dists = mark_dist, 
                              tn    = c[i],
                              bs    = c(0.1+0.001*c[i], 0.1 + 0.001*c[i], 0))}
head(markov_sim)

# degree of censoring (0.6722333)
sum(c == unlist(lapply(markov_sim, FUN = function(z){tail(z$times, 1)}))) / n

## (b)

# first approach: simply compute the integral directly (note that it is a sum)

# fit the Aalen-Johansen estimator
fit <- aalen_johansen(markov_sim)

fit$t      # all event times
fit$Lambda # the Nelson-Aalen estimator at all event times
fit$p      # the occupation probabilities at all event times

# computes the increments of the Nelson-Aalen estimator for j -> k
Delta_Lambda <- function(j, k) {
  # extracts the (j, k) entries of Lambda as a vector
  L <- sapply(fit$Lambda, function(z) z[j, k])
  # compute the jumps
  d <- diff(L)
  # all event times except the first (hence we exclude the first entry, namely zero)
  s <- fit$t[-1]
  # save a list of all event times with positive jumps for j -> k specifically
  list(s = s[d > 0], d = d[d > 0])
}

# define the Epanechnikov kernel
K <- function(x) {
  3/4 * (1 - x^2) * (abs(x) <= 1)
}

# computes mu manually for transition j -> k with bandwidth h
mu_sum <- function(time_grid, j, k, h) {
  DL <- Delta_Lambda(j, k)
  sapply(time_grid, function(t) sum(K((t - DL$s)/h) / h * DL$d))
}

# second approach: use density()

mu_dens <- function(time_grid, j, k, h){
  DL  <- Delta_Lambda(j, k)
  ds <- density(DL$s, weights = DL$d / sum(DL$d), kernel = "epanechnikov",
                bw = h / sqrt(5), from = min(time_grid), to = max(time_grid),
                n = length(time_grid))
  sum(DL$d) * ds$y
}
# need to divide by sqrt(5) since density treats bw as the standard deviation
# of the kernel, and the standard deviation of the Epanechnikov kernel is sqrt(5)

# test different constants here
C <- 10
h <- C * n^(-1/5)
time_grid <- seq(h, 40 - h, length.out = 200)

# check the maximum difference between the two approaches
print(max(abs(mu_sum(time_grid, 1, 2, h) - mu_dens(time_grid, 1, 2, h))))
print(max(abs(mu_sum(time_grid, 1, 3, h) - mu_dens(time_grid, 1, 3, h))))
print(max(abs(mu_sum(time_grid, 2, 3, h) - mu_dens(time_grid, 2, 3, h))))

## (c)

library(tidyverse)
C <- c(5, 20, 80) # some different constants
h_max <- max(C) * n^(-1/5)
time_grid <- seq(h_max, 40 - h_max, length.out = 200)

# some plots
# dark green: C = 5, dark blue: C = 20, dark red: C = 80

# 1 -> 2
ggplot() +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 1, 2, C[1] * n^(-1/5))),
            colour = "darkgreen") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 1, 2, C[2] * n^(-1/5))),
            colour = "darkblue") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 1, 2, C[3] * n^(-1/5))),
            colour = "darkred") +
  geom_function(fun = function(t) {0.04 + 0.001 * t}, colour = "black", xlim=c(h_max, 40 - h_max)) +
  theme_bw() + xlab("t") + ylab(expression(mu[12]))

# 1 -> 3
ggplot() +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 1, 3, C[1] * n^(-1/5))),
            colour = "darkgreen") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 1, 3, C[2] * n^(-1/5))),
            colour = "darkblue") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 1, 3, C[3] * n^(-1/5))),
            colour = "darkred") +
  geom_function(fun = function(t) {0.01}, colour = "black", xlim=c(h_max, 40 - h_max)) +
  theme_bw() + xlab("t") + ylab(expression(mu[13]))

# 2 -> 1
ggplot() +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 2, 1, C[1] * n^(-1/5))),
            colour = "darkgreen") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 2, 1, C[2] * n^(-1/5))),
            colour = "darkblue") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 2, 1, C[3] * n^(-1/5))),
            colour = "darkred") +
  geom_function(fun = function(t) {0.03}, colour = "black", xlim=c(h_max, 40 - h_max)) +
  theme_bw() + xlab("t") + ylab(expression(mu[23]))

# 2 -> 3
ggplot() +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 2, 3, C[1] * n^(-1/5))),
            colour = "darkgreen") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 2, 3, C[2] * n^(-1/5))),
            colour = "darkblue") +
  geom_line(mapping = aes(x = time_grid, y = mu_sum(time_grid, 2, 3, C[3] * n^(-1/5))),
            colour = "darkred") +
  geom_function(fun = function(t) {0.02 + 0.0005*t}, colour = "black", xlim=c(h_max, 40 - h_max)) +
  theme_bw() + xlab("t") + ylab(expression(mu[23]))


