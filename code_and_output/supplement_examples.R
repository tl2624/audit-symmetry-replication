# Setup -------------------------------------------------------------------

## Set working directory
setwd("../Replication")

library(randomizr)

# Table 1 in online supplement --------------------------------------------
z <- c(1, 1, 1, 0, 0, 1, 0, 0, 0, 1)
m <- c(1, 0, 0, 1, 0, 0, 1, 0, 0, 1)
y <- c(1, 0, 0, 1, 0, 0, 0, 0, 0, 0)

est_diff_in_Means <- mean(y[which(z == 1 & m == 1)]) -
  mean(y[which(z == 0 & m == 1)])
round(x = est_diff_in_Means, digits = 2)

## Function for conservative estimator of variance of post-stratified Diff-in-Means in Miratrix et al (2013)
post_strat_consv_var_est <- function(z, y, cov, cov_value, n_sims){
  
  n_k = sum(cov == cov_value)
  
  require(randomizr)
  
  Omega_sim = obtain_permutation_matrix(declaration = declare_ra(N = length(z),
                                                                 m = sum(z)),
                                        maximum_permutations = n_sims)
  
  ## Condition on assignments with at least one treated and one control unit
  cond_assigns = which(sapply(X = 1:ncol(Omega_sim),
                              FUN = function(x) { sum(Omega_sim[which(cov == cov_value), x]) > 0 & sum(1 - Omega_sim[which(cov == cov_value), x]) > 0 }))
  Omega_cond = Omega_sim[,cond_assigns]
  
  beta_1_k = mean(sapply(X = 1:ncol(Omega_cond),
                         FUN = function(x) { sum(1 - Omega_cond[which(cov == cov_value), x]) /
                             sum(Omega_cond[which(cov == cov_value), x]) } ))
  
  beta_0_k = mean(sapply(X = 1:ncol(Omega_cond),
                         FUN = function(x) { sum(Omega_cond[which(cov == cov_value), x]) /
                             sum(1 - Omega_cond[which(cov == cov_value), x]) } ))
  
  var_1_k = var(y[which(z == 1 & cov == cov_value)])
  var_0_k = var(y[which(z == 0 & cov == cov_value)])
  
  return((1/n_k) * (beta_1_k * var_1_k + beta_0_k * var_0_k + var_1_k + var_0_k))
  
}

var_est <- post_strat_consv_var_est(z = z,
                                    y = y,
                                    cov = m,
                                    cov_value = 1,
                                    n_sims = choose(n = length(z),
                                                    k = sum(z)))
round(x = var_est, digits = 2)

# Table 2 in online supplement --------------------------------------------
z <- c(1, 1, 1, 0, 0, 1, 0, 0, 0, 1)
m <- c(1, 0, 1, 1, 0, 0, 1, 0, 0, 1)
y <- c(1, 1, 0, 1, 0, 1, 0, 0, 1, 0)

N <- length(z)
n_1 <- sum(z)
n_0 <- N - n_1

## Lower bound of proportion of Always-Openers from Equation 9 in manuscript
lb_AOs <- (sum(m) + sum((1 - m) * y)) / N
ub_AOs <- 1
prop_AOs_space <- sort(seq(from = lb_AOs, to = ub_AOs, by = 1/N),
                       decreasing = TRUE)

diff_means <- mean(y[z == 1]) - mean(y[z == 0])
round(x = diff_means, digits = 2)

var_est <- var(y[z == 1])/n_1 + var(y[z == 0])/n_0
round(x = var_est, digits = 2)

point_ests <- sapply(X = prop_AOs_space,
                     FUN = function(x) { (1/x) * diff_means })
round(x = point_ests, digits = 2)

var_ests <- sapply(X = prop_AOs_space,
                   FUN = function(x) { (1/x)^2 * var_est })
round(x = var_ests, digits = 2)