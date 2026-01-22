#### Code PS1####

#Installing packages#¨
library(tidyverse)
library(ggplot2)
library(xtable)

##Q1###

#Simulate observations#

mc_f <- rnorm(n= 200, mean= 0, sd = 1)
e_f <-  rnorm(n= 200, mean= 0, sd = 1)
p_f <- 2*mc_f + e_f


##OLS estimation ###

# Dependent variable
y <- p_f

# Design matrix: intercept + mc_f
X <- cbind(1, mc_f)

# OLS estimator: (X'X)^(-1) X'y
beta_hat <- solve(t(X) %*% X) %*% t(X) %*% y

# Name the coefficients
rownames(beta_hat) <- c("alpha_p", "beta_p")
colnames(beta_hat) <- "estimate"

beta_hat

# Residuals and SEs
e_hat <- y - X %*% beta_hat
n <- length(y)
k <- ncol(X)
sigma2_hat <- as.numeric(t(e_hat) %*% e_hat / (n - k))
vcov_beta <- sigma2_hat * solve(t(X) %*% X)
se_beta <- sqrt(diag(vcov_beta))


#summarize the results#

results <- data.frame(
  Estimate = as.numeric(beta_hat),
  `Std. Error` = se_beta
)

rownames(results) <- c("$\\alpha_p$", "$\\beta_p$")
results

#Export results# 
print(
  xtable::xtable(results, digits = 3),
  type = "latex",
  include.rownames = TRUE
)

