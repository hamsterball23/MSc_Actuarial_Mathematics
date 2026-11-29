###################################
########## Practical 7.4 ##########
###################################

#########
### a ###
#########

sim_data <- function(
  seed,
  n = 2000,
  baseline_hazard_function = function(t) 1,
  beta = 1,
  C_sampler = function(n) {rexp(n, rate = 0.2)},
  X_sampler = function(n) {rnorm(n, mean = 0, sd = 1)},
  covariate_effect = identity   # g in the hazard lambda0(t) * exp(beta * g(X)); (e) uses g(x) = x^3
){
  set.seed(seed)
  C <- C_sampler(n)
  X <- X_sampler(n)

  # Sample from proportional hazard distribution by inversion:
  # S(t|x) = exp(-Lambda0(t) * exp(g(x)*beta)) = U  <=>  Lambda0(t) = -log(U) / exp(g(x)*beta)
  U <- runif(n)
  values_to_find <- -log(U) / exp(covariate_effect(X) * beta)

  # Cumulative baseline hazard Lambda0(t) = int_0^t lambda0(s) ds
  Lambda0 <- function(t) integrate(Vectorize(baseline_hazard_function), 0, t)$value

  # uniroot is scalar, so solve Lambda0(t) = v for each v separately
  Z <- vapply(
    values_to_find,
    function(v) uniroot(function(t) Lambda0(t) - v,
                        interval = c(0, 1), extendInt = "upX")$root,
    numeric(1)
  )

  # Create data
  return(
    data.frame(
      W = pmin(Z, C),
      delta = as.numeric(Z <= C),
      X = X
    )
  )
}

data <- sim_data(seed = 2026)



#########
### b ###
#########

# Partial log-likelihood (no ties):
# l_n(beta) = sum_i delta_i * [ beta*X_i - log( sum_{j in R(W_i)} exp(beta*X_j) ) ],
# R(t) = {j : W_j >= t}
partial_loglik <- function(beta, data){
  W <- data$W 
  delta <- data$delta
  X <- data$X

  at_risk <- outer(W, W, function(w_i, w_j) w_j >= w_i)   # [i, j] = 1(W_j >= W_i)
  S0 <- as.vector(at_risk %*% exp(beta * X))               # S^(0)(W_i, beta)
  sum(delta * (beta * X - log(S0)))
}

fit_prop_hazards <- function(data){
  opt <- optim(
    par = 0,
    fn = function(b) -partial_loglik(b, data),   # optim minimises
    method = "BFGS",
    hessian = TRUE
  )
  list(
    beta = opt$par,
    se = sqrt(1 / opt$hessian[1, 1]),   # observed information I_n(beta_hat)
    loglik = -opt$value
  )
}

ph_fit <- fit_prop_hazards(data)
ph_fit

# Sanity check against the survival package
library(survival)
cox_fit <- coxph(Surv(W, delta) ~ X, data = data)
summary(cox_fit)
#Hurrah we receive similar results


# Random survival forest
library(randomForestSRC)
fit_rsv <- rfsrc(
  Surv(W, delta) ~ X,
  data = data,
  ntree = 1000, nodesize = 20
)
(fit_rsv)

fit_rsv$time.interest    # time grid the curves are evaluated on (the distinct event times)
fit_rsv$survival.oob     # n x length(time.interest): out-of-bag Ŝ(t | X_i) for each training obs
fit_rsv$chf.oob          # same, cumulative hazard
fit_rsv$err.rate         # OOB error (1 - Harrell's C-index) as trees are added



#########
### c ###
#########
new_X <- data.frame(X = c(-0.5, 0.5))

# Cox: S(t|x) = exp(-Lambda0_hat(t) * exp(beta_hat * x)), Lambda0_hat = Breslow estimator.
# (predict(cox_fit, newdata) only gives the linear predictor beta_hat * x, not survival.)
cox_pred <- survfit(cox_fit, newdata = new_X)
cox_pred$time            # time grid
cox_pred$surv            # length(time) x 2: column 1 is X = -0.5, column 2 is X = 0.5

# Survival forest
rsf_pred <- predict(fit_rsv, newdata = new_X)
rsf_pred$time.interest   # time grid
rsf_pred$survival        

# Beran / condtional Kaplan-Meier estimators
beran <- function(data, x0, h){
  W <- data$W
  delta <- data$delta
  X <- data$X

  # Gaussian kernel weights
  weights <- dnorm((X - x0) / h)

  if (sum(weights) == 0)
    stop("All kernel weights are zero")
  
  weights <- weights / sum(weights)

  # Order observations by time
  ord <- order(W)
  time <- W[ord]
  status <- delta[ord]
  weights <- weights[ord]

  # Unique event times
  event_times <- sort(unique(time[status == 1]))

  # Conditional Kaplan-Meier estimator
  survival <- 1
  S <- numeric(length(event_times))

  for (k in seq_along(event_times)) {

    t <- event_times[k]

    # Conditional risk set
    risk <- sum(weights[time >= t])

    # Weighted events
    events <- sum(weights[time == t & status == 1])

    # Conditional hazard increment
    survival <- survival * (1 - events / risk)

    S[k] <- survival
  }

  return(
    data.frame(
      time = event_times,
      survival = S
    )
  )
}

beran(data, -0.5, 0.1)
beran(data, 0.5, 0.1)



#########
### d ###
#########

# Theoretical: lambda0 = 1  =>  Lambda0(t) = t  =>  S(t|x) = exp(-t * exp(beta * g(x)))
S_true <- function(t, x, beta = 1, covariate_effect = identity) {
  exp(-t * exp(beta * covariate_effect(x)))
}

library(ggplot2)

# Collect all predicted curves in one long data frame: (time, survival, model, x).
# The models are always fitted on / predicted at the observed X; covariate_effect only
# enters the true curve (it is how the data were generated, unknown to the models).
survival_curves <- function(data, fit_cox, fit_rsf, x_vals = c(-0.5, 0.5),
                            h = 0.1, t_max = 4, covariate_effect = identity){
  new_X <- data.frame(X = x_vals)
  cox <- survfit(fit_cox, newdata = new_X)
  rsf <- predict(fit_rsf, newdata = new_X)
  t_grid <- seq(0, t_max, length.out = 400)

  do.call(rbind, lapply(seq_along(x_vals), function(i){
    x <- x_vals[i]
    b <- beran(data, x, h)
    # covariate_effect = NULL means real data: no true curve to draw
    true_curve <- if (!is.null(covariate_effect))
      data.frame(time = t_grid, survival = S_true(t_grid, x, covariate_effect = covariate_effect), model = "True")
    curves_i <- rbind(
      true_curve,
      data.frame(time = cox$time,          survival = cox$surv[, i],     model = "Cox"),
      data.frame(time = rsf$time.interest, survival = rsf$survival[i, ], model = "RSF"),
      data.frame(time = b$time,            survival = b$survival,        model = "Beran")
    )
    curves_i$x <- paste("x =", x_vals[i])
    curves_i
  }))
}

plot_survival <- function(data, fit_cox, fit_rsf,
  x_vals = c(-0.5, 0.5),
  h = 0.1, t_max = 4,
  covariate_effect = identity,
  title = "Predicted survival"
){
  curves <- survival_curves(data, fit_cox, fit_rsf, x_vals = x_vals, h = h,
                            t_max = t_max, covariate_effect = covariate_effect)
  ggplot(curves, aes(time, survival, colour = model)) +
    geom_step(data = subset(curves, model != "True")) +
    geom_line(data = subset(curves, model == "True"), linewidth = 1) +
    facet_wrap(~ x) +
    scale_colour_manual(values = c(True = "black", Cox = "#1b9e77",
                                   RSF = "#d95f02", Beran = "#7570b3")) +
    coord_cartesian(xlim = c(0, t_max), ylim = c(0, 1)) +
    labs(x = "t", y = "S(t | x)", colour = "Model", title = title) +
    theme_minimal()
}

plot_survival(data, cox_fit, fit_rsv)



#########
### e ###
#########

# New data where the true hazard is exp(X^3), but we still only observe and model X
cube <- function(x) x^3
data_cube <- sim_data(seed = 2026, covariate_effect = cube)

# Refit both models on the new data (still using X, so the Cox model is misspecified)
cox_fit_cube <- coxph(Surv(W, delta) ~ X, data = data_cube)
summary(cox_fit_cube)

fit_rsv_cube <- rfsrc(
  Surv(W, delta) ~ X,
  data = data_cube,
  ntree = 1000, nodesize = 20
)

plot_survival(
  data_cube, cox_fit_cube, fit_rsv_cube,
  covariate_effect = cube,
  title = "Predicted survival, true hazard exp(X^3)"
)

# Interpretation:
# The true hazard is now exp(X^3). Since (+-0.5)^3 = +-0.125, the true survival curves
# at x = -0.5 and x = 0.5 are almost identical and close to the baseline exp(-t).
# The Cox model assumes log-hazard linear in X and is therefore misspecified. beta_hat
# (about 1.33) is a compromise slope through the cubic, driven mostly by the tails |X| > 1
# where X^3 is large. At x = +-0.5 this exaggerates the covariate effect: Cox overestimates
# survival at x = -0.5 and underestimates it at x = 0.5. This bias does not vanish as n grows.
# The Beran estimator and the random survival forest make no assumption about how X
# enters the hazard (local KM / data-driven splits on X), so they still track the true
# curves; they only pay in variance. In (d) the Cox model was best because it was the
# correct model; under misspecification the nonparametric methods win.



#########
### f ###
#########
data("cancer", package = "survival")
library(dplyr)


# Rename columns
cancer <- cancer |>
  mutate(
    W = time / 365,
    delta = (status == 2),
    X = age,
    .keep = "none"
  )

# Refit both models on the new data
cox_fit_cancer <- coxph(Surv(W, delta) ~ X, data = cancer)
summary(cox_fit_cancer)

fit_rsv_cancer <- rfsrc(
  Surv(W, delta) ~ X,
  data = cancer,
  ntree = 1000, nodesize = 20
)

plot_survival(
  cancer, cox_fit_cancer, fit_rsv_cancer,
  x_vals = c(45, 75),
  h = 5,                    # age is in whole years: h = 0.1 would only use patients aged exactly 45/75
  t_max = 3,                # time is in years (days / 365)
  covariate_effect = NULL,  # real data: no true curve
  title = "Predicted survival curves for cancer dataset"
) + labs(x = "Years")

# Interpretation:
# Older patients die sooner: all methods give lower survival at age 75 than at 45.
# Cox gives beta_hat = 0.019 (p = 0.04), i.e. each extra year multiplies the hazard by
# about 1.019, so 75 vs 45 gives a hazard ratio of exp(30 * 0.019) = 1.75.
# At age 75 the three methods agree closely: many patients are aged 70-80, so the local
# methods (Beran, RSF) have plenty of data and the Cox fit is supported there.
# At age 45 they disagree more, especially after about 1 year. Age ranges from 39 to 82
# (median 63), so only about 24 patients are within 5 years of 45. Beran and the RSF are
# therefore based on few observations and are noisy, while Cox borrows strength from the
# whole sample through the log-linear age effect. The age effect is also modest relative
# to the overall poor prognosis (advanced lung cancer), so the curves at 45 and 75 are
# not far apart.
