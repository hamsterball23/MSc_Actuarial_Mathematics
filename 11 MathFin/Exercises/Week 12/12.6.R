#########################
######### 10.8 ##########
#########################
library(tidyverse)

sim_black_scholes <- function(
  N,
  S0,
  seed,
  T = 1,
  nGrid = 2000,
  r = 0.03,
  sigma = 0.2
){
  set.seed(seed)
  times <- seq(0,T, length.out = nGrid + 1)

  drift_factors <- exp((r - sigma^2/2)*times)

  Z <- matrix(
    rnorm(nGrid*N, mean = 0, sd = 1),
    nrow = N, ncol = nGrid
  )
  Z <- cbind(rep(0, N), Z)

  random_term <- exp(sigma * sqrt(T/nGrid) * t(apply(Z, 1, cumsum))) # cumulative sum of Zs gives a discrete BM
  colnames(random_term) <- times
  rownames(random_term) <- 1:N

  return(
    S0*t(t(random_term)*drift_factors)
  )
}


#########
### a ###
#########
r <- 0.05
sigma <- 0.30

sim_black_scholes(20, 80, 2026, nGrid = 50, T = 100, r = r, sigma = sigma) |>
  as.data.frame() |>
  rownames_to_column(var = "simid") |>
  as_tibble() |>
  pivot_longer(
    cols = -simid,
    names_to = "time",
    values_to = "S",
    names_transform = list(time = as.double),
    values_transform = list(S = as.double)
  ) |>
  mutate(simid = as.factor(as.integer(simid))) |>
  ggplot(aes(x = time, y = S, color = simid, group = simid)) +
  geom_line(alpha = 0.5) +
  geom_function(fun = function(t){80*exp((r-sigma^2/2)*t)}, color = "black", linewidth = 1) +
  scale_y_log10() +
  labs(
    title = "Simulated Black-Scholes paths",
    subtitle = expression(paste(
      "10 paths,  ", S[0] == 80, ",  ", r == r, ",  ", sigma == sigma,
      ";  black line: median ", S[0] * e^{(r - sigma^2/2)*t}
    )),
    x = expression("Time " * t * " (years)"),
    y = expression("Stock price " * S[t] * " (log scale)")
  ) +
  theme_minimal()


# i) Pricing the call option

delegate_call_option <- function(paths, r, sigma, T, K){
  S_T <- paths[,ncol(paths)]

  return(
    exp(-r*T)*pmax(S_T-K, 0)
  )
}

sim_and_price_derivative <- function(
  r, 
  sigma,
  T,
  K,
  S0s,
  Ns,
  delegate = delegate_call_option,
  seed = 2026,
  nGrid = 1
){
  arbitrage_free_prices <- matrix(
    NA_real_,
    nrow = length(S0s), ncol = length(Ns),
    dimnames = list(
      S0s = S0s,
      Ns = Ns
    )
  )

  se <- matrix(
    NA_real_,
    nrow = length(S0s), ncol = length(Ns),
    dimnames = list(
      S0s = S0s,
      Ns = Ns
    )
  )

  seed <- seed
  for (i in seq_along(S0s)){
    S0 <- S0s[i]

    for (j in seq_along(Ns)){
      N <- Ns[j]
      
      paths <- sim_black_scholes(
        N, S0, seed = seed, nGrid = nGrid, T = T, r = r, sigma = sigma
      )

      sim_prices <- delegate(paths, r, sigma, T, K)
      arbitrage_free_prices[i,j] <- mean(sim_prices)
      se[i,j] <- sd(sim_prices)/sqrt(N)

      #Ready for next sim
      seed <- seed + 1
    }
  }

  return(
    list(
      arbitrage_free_prices=arbitrage_free_prices,
      se = se,
      args = list(
        r = r, 
        sigma = sigma,
        T = T,
        K = K,
        S0s = S0s,
        Ns = Ns,
        seed = seed
      )
    )
  )
}



arbitrage_free_prices_call <- sim_and_price_derivative(
  r = 0.03, 
  sigma = 0.2, 
  T =1,
  K = 100,
  S0s = c(80, 100, 120),
  Ns = c(100, 1000, 10000, 100000),
  delegate = delegate_call_option
)

# ii) Confidence intervals
K <- 100

price_call_option_black_scholes <- function(K, args){
  S0s <- args$S0s
  r <- args$r
  sigma <- args$sigma
  T <- args$T

  d1 <- (log(S0s/K) + (r + sigma^2/2)*T)/(sigma*sqrt(T))
  d2 <- d1 - sigma*sqrt(T)

  return(
    tibble(
      S0s = as.integer(S0s),
      true_price = S0s*pnorm(d1) - K*exp(-r*T)*pnorm(d2)
    )
  )
}
price_call_option_black_scholes(K, arbitrage_free_prices_call$args)

arb_prices_long <- arbitrage_free_prices_call$arbitrage_free_prices |>
  as.data.frame() |>
  rownames_to_column(var = "S0s") |>
  pivot_longer(
    -S0s,
    names_to = "Ns",
    values_to = "estimate"
  ) |>
  mutate(Ns = as.integer(Ns), S0s = as.integer(S0s)) |>
  left_join(
    price_call_option_black_scholes(K, arbitrage_free_prices_call$args),
    join_by(S0s == S0s)
  )

se_prices_long <- arbitrage_free_prices_call$se |>
  as.data.frame() |>
  rownames_to_column(var = "S0s") |>
  pivot_longer(
    -S0s,
    names_to = "Ns",
    values_to = "se"
  ) |>
  mutate(Ns = as.integer(Ns), S0s = as.integer(S0s))


alpha <- 0.05
confidence_intervals <- arb_prices_long |>
  left_join(se_prices_long, by = join_by(S0s == S0s, Ns == Ns)) |>
  rowwise() |>
  mutate(
    lower = estimate - qnorm(1-alpha/2)*se,
    upper = estimate + qnorm(1-alpha/2)*se
  ) |>
  mutate(
    true_in_interval = ifelse(
      lower <= true_price && true_price <= upper, 
      TRUE, 
      FALSE
    )
  )
(confidence_intervals)
#The true price falls inside 11 of the 12 intervals. 
# One miss is normal: at 95% you'd expect about 0.6 misses out of 12. 
# The miss at S0 = 100, N = 1000 is just barely outside.


confidence_intervals |>
  ggplot(aes(x = Ns, y = estimate)) +
  geom_line() +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.5, fill = "lightblue") +
  scale_x_log10() +
  facet_wrap(~S0s, scales = "free")


# iii)
errors <- confidence_intervals |>
  ungroup() |>
  mutate(abs_error = abs(estimate - true_price))

errors |>
  pivot_longer(
    cols = c(abs_error, se), 
    names_to = "quantity", 
    values_to = "value"
  ) |>
  ggplot(aes(x = Ns, y = value, color = quantity)) +
  geom_line() +
  geom_point() +
  scale_x_log10() +
  scale_y_log10() +
  facet_wrap(~S0s, labeller = label_both) +
  labs(
    x = expression(N), 
    y = "Error (log scale)", 
    color = NULL,
    title = "Monte Carlo error against number of simulations"
  ) +
  theme_minimal()

# Log-log slope of the standard error (theory: -1/2)
errors |>
  group_by(S0s) |>
  summarise(slope_se = coef(lm(log(se) ~ log(Ns)))[2])


#########
### b ###
#########

# i) Lookback option

delegate_lookback_option <- function(paths, r, sigma, T, K){
  S_max <- apply(paths, 1, max)

  return(
    exp(-r*T)*pmax(S_max-K, 0)
  )
}

lookback <- sim_and_price_derivative(
  r = 0.03,
  sigma = 0.2,
  T = 1,
  K = 110,
  S0s = 100,
  Ns = 10000,
  delegate = delegate_lookback_option,
  nGrid = 1000 # dt = T/nGrid = 0.001
)
(lookback$arbitrage_free_prices)
(lookback$se)

lookback$arbitrage_free_prices + c(-1,1)*qnorm(1-alpha/2)*lookback$se


# ii) Asian payoff option
delegate_asian_payoff_option <- function(paths, r, sigma, T, K){
  #Assumes uniform grid
  times <- colnames(paths) |> as.double()
  h <- times[2] - times[1]
  T <- times[length(times)]

  S_int <- 1/T * (h/2)*(2*rowSums(paths)-paths[,1]-paths[,length(times)])

  return(
    exp(-r*T)*pmax(S_int-K, 0)
  )
}

asian <- sim_and_price_derivative(
  r = 0.03,
  sigma = 0.2,
  T = 1,
  K = 100,
  S0s = 100,
  Ns = 10000,
  delegate = delegate_asian_payoff_option,
  nGrid = 1000 # dt = T/nGrid = 0.001
)
(asian$arbitrage_free_prices)
(asian$se)


# iii) Discretization bias
fine <- sim_black_scholes(10000, 100, seed = 2026, T =1, nGrid = 1000)
medium <- fine[,seq(1,ncol(fine), by = 10)]
coarse <- fine[,seq(1,ncol(fine), by = 100)]

fine_price <- delegate_lookback_option(fine, r = 0.03, sigma = 0.2, T = 1, K = 110)
medium_price <- delegate_lookback_option(medium, r = 0.03, sigma = 0.2, T = 1, K = 110)
coarse_price <- delegate_lookback_option(coarse, r = 0.03, sigma = 0.2, T = 1, K = 110)

mean(fine_price - coarse_price) #Whole difference
mean(fine_price - medium_price)
mean(medium_price - coarse_price)

sd(fine_price - coarse_price)/sqrt(nrow(fine)) # Whole difference (SE)
sd(fine_price - medium_price)/sqrt(nrow(fine))
sd(medium_price - coarse_price)/sqrt(nrow(fine))



# The coarse grid is a subset of the fine grid, so on every path
# max over the fine grid >= max over the coarse grid. The payoff
# (M - 110)^+ is increasing in the maximum M, so X_fine >= X_coarse
# pathwise, and the estimated price increases as dt is reduced.
# Both underestimate the continuous maximum, so the discrete price is
# biased downwards, and the bias shrinks as dt -> 0.
