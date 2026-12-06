###################################
########## Practical 8.3 ##########
###################################

#########
### a ###
#########
library(AalenJohansen)

mu12 <- function(t) {0.04 + 0.001*t}
mu13 <- function(t) {0.01}
mu21 <- function(t) {0.03}
mu23 <- function(t) {0.02+0.0005*t}

rates <- function(s, t, u) {
    if(s == 1){
      mu12(t) + mu13(t)
    } else if (s == 2){
      mu21(t) + mu23(t)
    }
    else{0}
}

dists <- function(s, t, u){
    if(s == 1){
        c(0, mu12(t), mu13(t))
    } else if(s == 2){
        c(mu21(t), 0, mu23(t))
    } else {
        c(0,0,0)
    }
}

n <- 30000
data <- vector("list", length = n)

set.seed(2026)

R <- runif(n, 10, 40)

# tn = R[i]: sim_path stops at the censoring time and adds (R[i], last state)
# if not absorbed, which is the format aalen_johansen() expects
for (i in 1:n){
  data[[i]] <- sim_path(
    i = 1,
    rates = rates,
    dists = dists,
    abs = c(FALSE, FALSE, TRUE),
    tn = R[i]
  )
}



#########
### b ###
#########

fit <- aalen_johansen(data)
times <- fit$t

# Nelson-Aalen increments dq_jk at each time point
q12 <- sapply(fit$Lambda, function(L) L[1, 2])
q13 <- sapply(fit$Lambda, function(L) L[1, 3])
q21 <- sapply(fit$Lambda, function(L) L[2, 1])
q23 <- sapply(fit$Lambda, function(L) L[2, 3])
dq12 <- diff(c(0, q12))
dq13 <- diff(c(0, q13))
dq21 <- diff(c(0, q21))
dq23 <- diff(c(0, q23))

# Epanechnikov kernel
K <- function(x) {0.75 * (1 - x^2) * (abs(x) <= 1)}

# Kernel estimator  mu_hat(t) = int h^-1 K((t - s) / h) dq(s) = sum h^-1 K((t - s_i) / h) dq(s_i)
mu_hat <- function(t, dq, h) {
  sapply(t, function(s) sum(K((s - times) / h) * dq) / h)
}

# Bandwidth h = c * n^(-1/5)
c_values <- c(5, 25, 50)
h_values <- c_values * n^(-1/5)
h_values



#########
### c ###
#########
library(ggplot2)

t_grid <- seq(0, 40, by = 0.1)

dq_list <- list("1 -> 2: mu_12(t) = 0.04 + 0.001t"  = dq12,
                "1 -> 3: mu_13(t) = 0.01"           = dq13,
                "2 -> 1: mu_21(t) = 0.03"           = dq21,
                "2 -> 3: mu_23(t) = 0.02 + 0.0005t" = dq23)
mu_list <- list(mu12, mu13, mu21, mu23)

bandwidth_labels <- paste0("c = ", c_values, "  (h = ", round(h_values, 2), ")")

# Estimates at interior times: at least h away from 0 and 40,
# so the kernel window stays inside [0, 40]
estimates <- data.frame()
truth <- data.frame()
for (j in seq_along(dq_list)) {
  transition <- names(dq_list)[j]
  truth <- rbind(truth, data.frame(transition = transition, t = t_grid,
                                   rate = sapply(t_grid, mu_list[[j]])))
  for (m in seq_along(h_values)) {
    h <- h_values[m]
    t_int <- t_grid[t_grid >= h & t_grid <= 40 - h]
    estimates <- rbind(estimates, data.frame(transition = transition, t = t_int,
                                             rate = mu_hat(t_int, dq_list[[j]], h),
                                             bandwidth = bandwidth_labels[m]))
  }
}
estimates$bandwidth <- factor(estimates$bandwidth, levels = bandwidth_labels)

ggplot() +
  geom_line(data = estimates, aes(t, rate, colour = bandwidth), linewidth = 0.7) +
  geom_line(data = truth, aes(t, rate), colour = "black", linewidth = 1, linetype = "dashed") +
  facet_wrap(~ transition, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = c("#E69F00", "#009E73", "#0072B2")) +
  labs(x = "t", y = "Transition rate", colour = "Bandwidth",
       title = "Kernel estimates of the transition rates",
       subtitle = "Dashed black line: true rate") +
  theme_bw(base_size = 13) +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"))

