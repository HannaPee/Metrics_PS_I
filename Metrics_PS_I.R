#### Code PS1####

#Installing packages#¨
library(tidyverse)
library(ggplot2)
library(xtable)

##Q1###

#Drawing a sample#

mc_f <- rnorm(n= 200, mean= 0, sd = 1)
e_f <-  rnorm(n= 200, mean= 0, sd = 1)
p_f <- 2*mc_f + e_f


##OLS estimation ###

#Create a OLS function#

# Dependent variable

OLS_estim <- function(x_1,y_1) {

y <- y_1

# Design matrix: intercept + mc_f
X <- cbind(1, x_1)

# OLS estimator: (X'X)^(-1) X'y
beta_hat <- solve(t(X) %*% X) %*% t(X) %*% y

# Name the coefficients
rownames(beta_hat) <- c("alpha", "beta")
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

rownames(results) <- c("$\alpha$", "$\beta$")
results

#Export results# 
print(
  xtable::xtable(results, digits = 3),
  type = "latex",
  include.rownames = TRUE
)

return(results)
}


# Run the first OLS# 

result_1 <- OLS_estim(mc_f, p_f)


# Run the second OLS# 

result_2 <- OLS_estim(p_f, mc_f)


## New randomizations and new estimations## 
e_f2 <- rnorm(n=200, mean= 0, sd = 1)
p_f2 <- rnorm (n=200, mean = 0, sd = 1)
mc_f2 = 0.5*p_f2 + e_f2

#OLS 3# 
result_3 <- OLS_estim(p_f2, mc_f2)

#OLS 4# 

result_4 <- OLS_estim(mc_f2, p_f2)


