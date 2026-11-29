# Solutions to practical exercises week 11 StatIns

## Practical exercise 1

# a.

library(splines)
library(muhaz)
library(tidyverse)
library(gridExtra)
set.seed(2026)
n <- 5000  # number of observations
Z <- rlnorm(n, meanlog = 2, sdlog = 0.5)  # survival times
C <- rlnorm(n, meanlog = 2.5, sdlog = 0.5)  # censoring times
delta <- ifelse(Z <= C, 1, 0)  # event indicator
W_obs <- pmin(Z, C)  # observed times

poisson_reg_survival <- function(W, delta, K){
  
  # Intervals [t_{k-1}, t_k)
  t <- quantile(c(0, W, Inf), probs = seq(0, 1, length.out = K + 1))
  
  # Initialise d_k and r_k
  d_k <- r_k <- numeric(K)
  for (k in 1:K){
    in_interval <- (W > t[k]) & (W <= t[k + 1])
    d_k[k] <- sum(delta[in_interval])
    r_k[k] <- sum(pmin(W, t[k + 1]) - pmin(W, t[k]))
  }
  
  # Construct the dataset for GLM
  data_glm <- data.frame(d_k = d_k, r_k = r_k, x = factor(1:K), x2 = t[1:(K)])
  
  # Fit the model using GLMs with Poisson family
  fit  <- glm(d_k ~ x + offset(log(r_k))            , family = poisson, data = data_glm)
  fit2 <- glm(d_k ~ ns
               + offset(log(r_k)), family = poisson, data = data_glm)
  
  plot_frame <- data.frame("time"     = t[-length(t)],
                           "pois_reg" = predict(fit, type="response", data=data_glm)/data_glm$r_k,
                           "pois_spl" = predict(fit2,type="response", data=data_glm)/data_glm$r_k)
  
  return ( 
    ggplot(plot_frame, aes(x = time)) +
      geom_step(aes(y = pois_reg), color = "dodgerblue3") +
      geom_step(aes(y = pois_spl), color = "red",  linetype = "twodash") + 
      geom_vline(xintercept = plot_frame$time,  linetype = "twodash", alpha = 0.3) +
      ggtitle(paste("K=", K)) + theme_bw()
  ) 
  
}

theoretical_frame <- data.frame("time" = seq(0, 13.4, length.out = 100)) %>% 
  mutate("curve" = dlnorm(time, meanlog = 2, sdlog = 0.5)/plnorm(time, meanlog = 2, sdlog = 0.5, lower.tail = FALSE))

# blue is ordinary Poisson regression, red is with splines
poisson_reg_survival(W = W_obs, delta, K = 15) +
  geom_line(data = theoretical_frame, aes(x = time, y =  curve), color = "black") +
  theme_bw()

# b.

data(cancer, package="survival")
head(cancer)

W_cancer <- cancer$time
delta_cancer <- cancer$status - 1

K <- c(2,5, 7, 10, 12, 15)
plot_mult_frame <- lapply(K, function(k) poisson_reg_survival(W = W_cancer, delta = delta_cancer, K = k))
grid.arrange(grobs = plot_mult_frame, nrow = 2, ncol = 3,  top = "Pois: blue, Pois_spline: red")

## Practical Exercise 2

library(actuar)
library(ggplot2)

# a.

hill_estimator <- function(data_sorted, delta_ord) {
  n <- length(data_sorted)
  k_upper <- as.integer(n)
  
  hill_values <- rep(NA, k_upper)
  hill_cens_values <- rep(NA, k_upper)
  
  for (i in 1:(k_upper)){
    hill_values[i] <- mean(log(data_sorted[1:(n - i)]) - log(data_sorted[n -i + 1]))
    hill_cens_values[i] <- hill_values[i]/mean(delta_ord[1:(n-i)])
    print(i)
  }
  return(data.frame(k = (k_upper:1), hill = hill_values, hill_cens = hill_cens_values))
}

#Simulating data
n <- 10^5
?rpareto2
Z<- rpareto2(n, min=1, shape = 2, scale=1)
C<- rpareto2(n, min=1, shape= 1/2, scale = 1)
W<- pmin(Z,C)
d <- (Z<C)


order <- order(W, decreasing = TRUE)
data_sorted <- W[order]
d_ord <- d[order]

hill_data <- hill_estimator(data_sorted, d_ord)

# Create the Hill plot using ggplot2
# disregard the first 500 observations to make the tendencies in the plots
# more clear
ggplot(hill_data[1:99500,], aes(x = k, y = hill)) +
  geom_line(color = "blue") +
  geom_line(aes(x = k, y = hill_cens), color ="red")+
  labs(title = "Hill Plot", x = "Order Statistics (k)", y = "Hill Estimator") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  geom_hline(yintercept=0.5)+
  geom_hline(yintercept=0.4)

1/(2+0.5) # (=0.4) the index of the observed values, compare with the 
          # true value (0.5)

# b.

Z<- rpareto2(n, min=1, shape = 1/2, scale=1)
C<- rpareto2(n, min=1, shape= 2, scale = 1)
W<- pmin(Z,C)
d <- (Z<C)


order <- order(W, decreasing = TRUE)
data_sorted <- W[order]
d_ord <- d[order]

hill_data <- hill_estimator(data_sorted, d_ord)

# Create the Hill plot
ggplot(hill_data[1:99500,], aes(x = k, y = hill)) +
  geom_line(color = "blue") +
  geom_line(aes(x = k, y = hill_cens), color ="red") +
  labs(title = "Hill Plot", x = "Order Statistics (k)", y = "Hill Estimator") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  geom_hline(yintercept=2) +
  geom_hline(yintercept=0.4)

# the situation is reversed, but the censored Hill estimator still clearly
# hits the target much better

# c.

# Note that C is heavier than Z
Z<- rburr(n, shape1 = 1, shape2= 2)
C<- rburr(n, shape1 = 1, shape2= 1/2)
W<- pmin(Z,C)
d <- (Z<C)

order <- order(W, decreasing = TRUE)
data_sorted <- W[order]
d_ord <- d[order]

hill_data <- hill_estimator(data_sorted, d_ord)

#Create the Hill plot
ggplot(hill_data, aes(x = k, y = hill)) +
  geom_line(color = "blue") +
  geom_line(aes(x = k, y = hill_cens), color ="red") +
  labs(title = "Hill Plot", x = "Order Statistics (k)", y = "Hill Estimator") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))+xlim(1, 5000) + ylim(0,2)


#Different parameters
Z<- rburr(n, shape1 = 1, shape2= 1/2)
C<- rburr(n, shape1 = 1, shape2= 2)
W<- pmin(Z,C)
d <- (Z<C)

order <- order(W, decreasing = TRUE)
data_sorted <- W[order]
d_ord <- d[order]

hill_data <- hill_estimator(data_sorted, d_ord)

#Create the Hill plot
ggplot(hill_data, aes(x = k, y = hill)) +
  geom_line(color = "blue") +
  geom_line(aes(x = k, y = hill_cens), color ="red") +
  labs(title = "Hill Plot", x = "Order Statistics (k)", y = "Hill Estimator") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))+xlim(1, 5000) + ylim(0,4)+
  geom_hline(yintercept = 2)



