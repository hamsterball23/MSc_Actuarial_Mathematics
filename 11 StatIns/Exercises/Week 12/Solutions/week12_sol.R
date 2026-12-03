# Solutions to practical exercises week 12 StatIns

## Practical exercise 3

# (b)

## i.

# Creating log-rank test
log_rank_test <- function(Wa,Wb, n, deltaa, deltab){
  W <- c(Wa, Wb)
  
  uncensoredW <- W[as.logical(c(deltaa,deltab))]
  O_A <- length(Wa[deltaa])
  Wa_uncens <- Wa[as.logical(deltaa)]
  Wb_uncens <- Wb[as.logical(deltab)]
  
  
  N_a_vec <- sapply(uncensoredW, function(t) sum(Wa_uncens >= t))
  N_b_vec <- sapply(uncensoredW, function(t) sum((Wb_uncens >= t)))
  N_vec <- N_a_vec + N_b_vec
  
  
  # Precompute EA and V using vectorized operations
  EA_vec <- N_a_vec / N_vec
  Sum_EA <- sum(EA_vec)
  
  V_vec <- N_a_vec * N_b_vec / N_vec^2
  Sum_V <- sum(V_vec)
  
  result <-(O_A-Sum_EA)/sqrt(Sum_V)
  return(result)
}

simul_fun <- function(k, n, Za_ra, Zb_ra, Ca_ra, Cb_ra){
  Hold <- rep(NA, k)
  for (i in 1:k){
    #Group A
    Za <- rexp(n, rate = Za_ra)
    Ca <- rexp(n, rate = Ca_ra)
    Wa <- pmin(Za,Ca)
    deltaa <- as.numeric(Za <= Ca)
    
    #Group B
    Zb <- rexp(n, rate = Zb_ra)
    Cb <- rexp(n, rate = Cb_ra)
    Wb <- pmin(Zb,Cb)
    deltab <- as.numeric(Zb <= Cb)
    Hold[i] <-log_rank_test(Wa,Wb, n, deltaa, deltab)
    #print(i)
    
  }
  return(Hold)
}

set.seed(2026)
Same_group <- simul_fun(k = 500, n = 1000, Za_ra = 2, Zb = 2, Ca_ra = 2, Cb_ra = 2)

# exactly 0.95 as expected (with this seed)
mean((Same_group < qnorm(0.975))*(Same_group > qnorm(0.025))) 
hist(Same_group)

## ii.

set.seed(2026)
T1 <- simul_fun(k = 500, n = 1000, Za_ra = 2, Zb = 2.1, Ca_ra = 2, Cb_ra = 2.1)
T2 <- simul_fun(k = 500, n = 1000, Za_ra = 2, Zb = 2.2, Ca_ra = 2, Cb_ra = 2.2)
T3 <- simul_fun(k = 500, n = 1000, Za_ra = 2, Zb = 2.3, Ca_ra = 2, Cb_ra = 2.3)
T4 <- simul_fun(k = 500, n = 1000, Za_ra = 2, Zb = 2.4, Ca_ra = 2, Cb_ra = 2.4)

# compute number of accepted null hypotheses
mean((T1 < qnorm(0.975))*(T1 > qnorm(0.025)))
mean((T2 < qnorm(0.975))*(T2 > qnorm(0.025)))
mean((T3 < qnorm(0.975))*(T3 > qnorm(0.025)))
mean((T4 < qnorm(0.975))*(T4 > qnorm(0.025)))

## iii.

#scale = tau, shape = gamma
wei_hazard <- function(t, shape, scale){
  shape/scale * (t/scale)^(shape-1)
}

x <- seq(0,10, length.out = 1000)
plot(x, wei_hazard(x, 2, 5))


simul_fun_wei <- function(k, n){
  Hold <- rep(NA, k)
  for (i in 1:k){
    #Group A
    Za <- rexp(n, rate = 0.17)
    Ca <- rexp(n, rate = 0.17)
    Wa <- pmin(Za,Ca)
    deltaa <- as.numeric(Za <= Ca)
    
    #Group B
    Zb <- rweibull(n, shape = 2, scale = 5)
    Cb <- rweibull(n, shape = 2, scale = 5)
    Wb <- pmin(Zb,Cb)
    deltab <- as.numeric(Zb <= Cb)
    
    #Combine
    W <- c(Wa, Wb)
    
    uncensoredW <- W[as.logical(c(deltaa,deltab))]
    O_A <- length(Wa[deltaa])
    Wa_uncens <- Wa[as.logical(deltaa)]
    Wb_uncens <- Wb[as.logical(deltab)]
    
    
    N_a_vec <- sapply(uncensoredW, function(t) sum(Wa_uncens >= t))
    N_b_vec <- sapply(uncensoredW, function(t) sum((Wb_uncens >= t)))
    N_vec <- N_a_vec + N_b_vec
    
    
    # Precompute EA and V using vectorized operations
    EA_vec <- N_a_vec / N_vec
    Sum_EA <- sum(EA_vec)
    
    V_vec <- N_a_vec * N_b_vec / N_vec^2
    Sum_V <- sum(V_vec)
    
    
    Hold[i] <-(O_A-Sum_EA)/sqrt(Sum_V)
    print(i)
    
  }
  return(Hold)
}

set.seed(2026)
test_size <- simul_fun_wei(k = 500, n = 1000)

mean((test_size < qnorm(0.975))*(test_size > qnorm(0.025)))
hist(test_size)

## Practical exercise 4

# Load necessary libraries
library(survival)
library(randomForestSRC)
library(tidyverse)

# (a)

set.seed(2026)
n <- 2000
X <- rnorm(n)
beta <- c(1)
Lambda0 <- function(t) 1 * t #cumulative hazard
T0 <- rexp(n, 1)
Z <- T0 * exp(X * beta)
#Z <- T0 * exp(X^(3) * beta)
C <- rexp(n, 0.2)
W <- pmin(Z, C)
delta <- as.numeric(Z <= C)

# Create data frame
data_sim <- data.frame("time" = W, "status" = delta, "X"=X)

# (b)

# Fit Cox PH model
#help(Surv)
(cox_model_sim <- coxph(Surv(time, status) ~ ., data = data_sim))

# Fit survival forest
surv_forest_sim    <- rfsrc(Surv(time, status) ~ ., data = data_sim, 
                            ntree = 1000, nodesize = 20)
surv_forest_sim

# c.

# Define new covariate values
new_covariates_sim_1  <- data.frame(X = 0.5)
new_covariates_sim_2  <- data.frame(X = -0.5)

# Predict survival for Cox model
pred_cox_sim_1  <- survfit(cox_model_sim, newdata = new_covariates_sim_1) # help(survfit)
pred_cox_sim_2  <- survfit(cox_model_sim, newdata = new_covariates_sim_2)

# Predict survival for survival forest
pred_forest_sim_1  <- predict(surv_forest_sim, newdata = new_covariates_sim_1)
pred_forest_sim_2  <- predict(surv_forest_sim, newdata = new_covariates_sim_2)


survival_cox_sim_1  <- (pred_cox_sim_1$surv)
survival_cox_sim_2  <- (pred_cox_sim_2$surv)
survival_forest_sim_1  <- (pred_forest_sim_1$survival)
survival_forest_sim_2  <- (pred_forest_sim_2$survival)

# Calculate true cumulative hazard
true_survival1 <- function(t) {
  exp(-exp(-beta * t((new_covariates_sim_1))) * Lambda0(t))
  #  exp(-exp(-beta * t((new_covariates_sim_1^3))) * Lambda0(t))
}
true_survival2 <- function(t) {
  exp(-exp(-beta * t((new_covariates_sim_2))) * Lambda0(t))
  #  exp(-exp(-beta * t((new_covariates_sim_2^3))) * Lambda0(t)) 
}
times <- seq(0, max(c(pred_cox_sim_1$time, pred_cox_sim_2$time)), length.out = 1000)
true_survival1 <- (sapply(times, true_survival1))
true_survival2 <- (sapply(times, true_survival2))

# Beran (we skip kNN)
eps_sim    <- 0.3
data_sim_1  <- data_sim[data_sim$X<(new_covariates_sim_1$X+eps_sim) & data_sim$X>(new_covariates_sim_1$X-eps_sim),]
data_sim_2  <- data_sim[data_sim$X<(new_covariates_sim_2$X+eps_sim) & data_sim$X>(new_covariates_sim_2$X-eps_sim),]
Beran_sim_1  <- survfit(Surv(time, status) ~ 1, data = data_sim_1)
Beran_sim_2  <- survfit(Surv(time, status) ~ 1, data = data_sim_2)

# d.

ggplot(data = data.frame("t" = pred_cox_sim_1$time, "cox_1" = survival_cox_sim_1, "factor" = "Cox, X=0.5"), aes(x = t)) +
  geom_line(aes(y = cox_1, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = pred_cox_sim_2$time, "cox_2" = survival_cox_sim_2, "factor" = "Cox, X=-0.5"), aes(x = t, y = cox_2, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = pred_forest_sim_1$time, "forrest_1" = as.vector(survival_forest_sim_1), "factor" = "Forrest X=0.5"), 
            aes(x = t, y = forrest_1, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = pred_forest_sim_2$time, "forrest_2" = as.vector(survival_forest_sim_2), "factor" = "Forrest X=-0.5"), 
            aes(x = t, y = forrest_2, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = Beran_sim_1$time, "Beran_1" = Beran_sim_1$surv, "factor" = "Beran, X=0.5"), 
            aes(x = t, y = Beran_1, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = Beran_sim_2$time, "Beran_2" = Beran_sim_2$surv, "factor" = "Beran, X=-0.5"), 
            aes(x = t, y = Beran_2, color = factor, linetype = factor)) + 
  geom_line(data = data.frame("t" = times, "True_1" = true_survival1, "factor" = "True, X=0.5"), 
            aes(x = t, y = True_1, color = factor, linetype = factor)) + 
  geom_line(data = data.frame("t" = times, "True_2" = true_survival2, "factor" = "True, X=-0.5"), 
            aes(x = t, y = True_2, color = factor, linetype = factor)) + 
  xlim(0, 7) + 
  ylab("Survival_prob") + 
  scale_colour_manual(values = c("dodgerblue", "dodgerblue", "red", "red", "darkgreen", "darkgreen", "black", "black")) +
  scale_linetype_manual(values = c("dashed", "dashed", "twodash", "twodash", "longdash", "longdash", "solid", "solid")) +
  theme_bw()

# as expected, the Cox model performs the best, since it is correctly specified

# (e)

# see the commented out code

# now Cox performs the worst, while the forest and Beran estimators perform okay

# (f)

# Load data
cancer_data <- survival::cancer %>%
  mutate(status = status - 1)

head(cancer_data)
# Fit Cox PH model
cox_cancer <- coxph(Surv(time, status) ~ age , data = cancer_data)

# Fit survival forest
surv_forest_cancer <- rfsrc(Surv(time, status) ~ age, data = cancer_data, 
                            ntree = 1000,nodesize = 20)
# Define new covariate values
new_covariates_cancer_1 <- data.frame("age" = 45)
new_covariates_cancer_2 <- data.frame("age" = 75)

# Predict survival for Cox model
pred_cox_cancer_1 <- survfit(cox_cancer, newdata = new_covariates_cancer_1)
pred_cox_cancer_2 <- survfit(cox_cancer, newdata = new_covariates_cancer_2)

# Predict survival for survival forest
pred_forest_cancer_1 <- predict(surv_forest_cancer, newdata = new_covariates_cancer_1)
pred_forest_cancer_2 <- predict(surv_forest_cancer, newdata = new_covariates_cancer_2)


survival_cox_cancer_1 <- (pred_cox_cancer_1$surv)
survival_cox_cancer_2 <- (pred_cox_cancer_2$surv)
survival_forest_cancer_1 <- (pred_forest_cancer_1$survival)
survival_forest_cancer_2 <- (pred_forest_cancer_2$survival)

#Beran
eps_cancer <- 5
data_cancer_subset_1 <- cancer_data[cancer_data$age<(new_covariates_cancer_1$age+eps_cancer) & cancer_data$age>(new_covariates_cancer_1$age-eps_cancer),]
data_cancer_subset_2 <- cancer_data[cancer_data$age<(new_covariates_cancer_2$age+eps_cancer) & cancer_data$age>(new_covariates_cancer_2$age-eps_cancer),]


Beran_cancer_1 <- survfit(Surv(time, status) ~ 1, data = data_cancer_subset_1)
Beran_cancer_2 <- survfit(Surv(time, status) ~ 1, data = data_cancer_subset_2)

ggplot(data = data.frame("t" = pred_cox_cancer_1$time, "cox_1" = survival_cox_cancer_1, "factor" = "Cox, Age=45"), aes(x = t)) +
  geom_line(aes(y=cox_1, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = pred_cox_cancer_2$time, "cox_2" = survival_cox_cancer_2, "factor" = "Cox, Age=75"), aes(x = t, y = cox_2, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = pred_forest_cancer_1$time, "forrest_1" =  as.vector(survival_forest_cancer_1), "factor" = "Forrest, Age=45"), 
            aes(x = t, y = forrest_1, color = factor, linetype = factor)) +
  geom_line(data = data.frame("t" = pred_forest_cancer_2$time, "forrest_2" =  as.vector(survival_forest_cancer_2), "factor" = "Forrest, Age=75"), 
            aes(x = t, y = forrest_2, color = factor, linetype = factor))+
  geom_line(data = data.frame("t" = Beran_cancer_1$time, "Beran_1" =  Beran_cancer_1$surv,"factor" = "Beran, Age=45"), aes(x = t, y = Beran_1, color = factor, linetype = factor))+
  geom_line(data = data.frame("t" = Beran_cancer_2$time, "Beran_2" =  Beran_cancer_2$surv,"factor" = "Beran, Age=75"), aes(x = t, y = Beran_2, color = factor, linetype = factor))+ 
  ylab("Survival_prob")+ 
  ylab("Survival_prob") + 
  scale_colour_manual(values = c("dodgerblue", "dodgerblue", "red", "red", "darkgreen", "darkgreen")) +
  scale_linetype_manual(values = c("dashed", "dashed", "twodash", "twodash", "longdash", "longdash")) + theme_bw()


