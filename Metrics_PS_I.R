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

##Q2###

set.seed(123)

# Parameters
k <- 50
alpha <- 0.6
beta <- 0.6
sigma <- sqrt(1/4)
prop_foreign <- 0.3
Ns <- c(50, 100, 250, 500, 1000)
n_sims <- 100

# Create an empty data frame to store results
results <- data.frame(
  N = integer(),
  beta_sd = numeric()
)

for (N in Ns) {
  beta_hats <- numeric(n_sims)
  
  for (sim in 1:n_sims) {
    # Simulate fi
    fi <- rbinom(N, size = k, prob = prop_foreign) / k
    
    # Simulate epsilon
    epsilon <- rnorm(N, mean = 0, sd = sigma)
    
    # Simulate yi
    yi <- alpha + beta * fi + epsilon
    
    # Construct design matrix X
    X <- cbind(1, fi)
    
    # OLS estimator using matrix formula
    beta_hat <- solve(t(X) %*% X) %*% t(X) %*% yi
    
    # Save beta_hat
    beta_hats[sim] <- beta_hat[2]
  }
  
  # Save standard deviation of beta_hat in the results data frame
  results <- rbind(results, data.frame(N = N, beta_sd = sd(beta_hats)))
}

# View the table
print(results)


#Plotting the results# 

ggplot(results, aes(x = N, y = beta_sd)) +
  geom_point(color = "blue", size = 3) +
  geom_line(color = "blue") +
  scale_x_continuous(breaks = Ns) +
  labs(x = "Number of schools (N)", y = "Standard deviation of beta_hat")

# Save the ggplot as a PDF
ggsave("beta_sd_plot.pdf", plot = last_plot(), width = 6, height = 4)

### D ####

set.seed(123)

# Parameters
ks <- c(15,50,150)
alpha <- 0.6
beta <- 0.6
sigma <- sqrt(1/4)
prop_foreign <- 0.3
Ns <- c(50, 100, 250, 500, 1000)
n_sims <- 100

# Create a data frame to store results
results <- data.frame(
  N = integer(),
  k = integer(),
  beta_sd_ = numeric()
)

for (k in ks) {

  for (N in Ns) {
   beta_hats <- numeric(n_sims)
  
   for (sim in 1:n_sims) {
    # Simulate fi
    fi <- rbinom(N, size = k, prob = prop_foreign) / k
    
    # Simulate epsilon
    epsilon <- rnorm(N, mean = 0, sd = sigma)
    
    # Simulate yi
    yi <- alpha + beta * fi + epsilon
    
    # Construct design matrix X
    X <- cbind(1, fi)
    
    # OLS estimator using matrix formula
    beta_hat <- solve(t(X) %*% X) %*% t(X) %*% yi
    
    # Save beta_hat
    beta_hats[sim] <- beta_hat[2]
    }
  
    # Save standard deviation of beta_hat in the results data frame
    results <- rbind(results, data.frame(N = N, k = k, beta_sd = sd(beta_hats)))
  }

}

# View the table
print(results)


## Plot everything## 

results$k <- factor(results$k)

ggplot(results, aes(x = N, y = beta_sd, color = k)) +
  geom_point(size = 3) +           # points for each N
  geom_line(size = 1) +            # connect points with line
  scale_color_manual(values = c("blue", "red", "green"), 
                     labels = c("k = 15", "k = 50", "k= 150")) +
  scale_x_continuous(breaks = unique(results$N)) +
  labs(x = "Number of schools (N)",
       y = "Standard deviation of beta_hat",
       color = "Class size (k)")

# Save the ggplot as a PDF
ggsave("beta_sd_plot_2.pdf", plot = last_plot(), width = 6, height = 4)



## e ### 

set.seed(123)

# Parameters
ks <- c(15,50,150)
alpha <- 0.6
sigma <- sqrt(1/4)
prop_foreign <- 0.3
N <- 500
n_sims <- 1000

# Create a data frame to store results
results_3 <- data.frame(
  k = integer(),
  beta_hat_mean = numeric(), 
  beta_hat_sd = numeric()
)

for (k in ks) {
    beta_hats <- numeric(n_sims)
    
    for (sim in 1:n_sims) {
      # Simulate fi
      fi <- rbinom(N, size = k, prob = prop_foreign) / k
      
      # Simulate epsilon
      epsilon <- rnorm(N, mean = 0, sd = sigma)
      
      # Simulate yi
      yi <- alpha + 10*(fi-0.5)^5 + epsilon
      
      # Construct design matrix X
      X <- cbind(1, fi)
      
      # OLS estimator using matrix formula
      beta_hat <- solve(t(X) %*% X) %*% t(X) %*% yi
      
      # Save beta_hat
      beta_hats[sim] <- beta_hat[2]
    }
    
    # Save standard deviation of beta_hat in the results data frame
    results_3 <- rbind(results_3, data.frame(k = k, beta_hat_mean = mean(beta_hats), beta_hat_sd = sd(beta_hats)))
  
}

# View the table
print(results_3)

#Export results# 
print(
  xtable::xtable(results_3, digits = 3),
  type = "latex",
  include.rownames = TRUE
)



