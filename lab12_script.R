# Lab 12

# Learning Objectives:
# 1. Compute Gelman-Rubin diagnostics.
# 2. Implement the Gibbs sampler.
# 3. Compare Gibbs and Metropolis-Hastings.

library(coda)

# Exercise 1: Gelman-Rubin Diagnostic
set.seed(123)

# Note: metropolis_rw was defined in Lab 11 (included below if not loaded)
if (!exists("metropolis_rw")) {
  metropolis_rw <- function(target, proposal_sd, n_samples, initial_value = 0) {
    samples <- numeric(n_samples)
    x <- initial_value
    accepted <- 0
    for (i in 1:n_samples) {
      y <- rnorm(1, mean = x, sd = proposal_sd)
      alpha <- min(1, target(y) / target(x))
      if (runif(1) < alpha) {
        x <- y
        accepted <- accepted + 1
      }
      samples[i] <- x
    }
    return(list(samples = samples, acceptance_rate = accepted / n_samples))
  }
}

# Function to compute R-hat manually
compute_rhat <- function(chains) {
  m <- length(chains)          # number of chains
  n <- length(chains[[1]])     # length of each chain
  
  # Within-chain variance
  W <- mean(sapply(chains, var))
  
  # Between-chain variance
  chain_means <- sapply(chains, mean)
  overall_mean <- mean(chain_means)
  B <- n / (m - 1) * sum((chain_means - overall_mean)^2)
  
  # Estimated variance
  V_hat <- (1 - 1/n) * W + (1/n) * B
  
  # R-hat
  R_hat <- sqrt(V_hat / W)
  return(R_hat)
}

# Generate multiple chains
target_normal <- function(x) dnorm(x, mean = 0, sd = 1)

n_chains <- 4
n_samples <- 5000
proposal_sd <- 1

chains <- list()
for (i in 1:n_chains) {
  start <- rnorm(1, mean = 0, sd = 5)     # Overdispersed starts
  result <- metropolis_rw(target_normal, proposal_sd,
                          n_samples, start)
  chains[[i]] <- result$samples
}

# Compute R-hat manually
rhat <- compute_rhat(chains)
cat("Manual R-hat:", rhat, "
")

# Using coda package
mcmc_list <- as.mcmc.list(lapply(chains, function(x) as.mcmc(x)))
gelman.diag(mcmc_list)

# Exercise 2: Convergence Diagnostics

# Function to run and diagnose
diagnose_mcmc <- function(chains) {
  mcmc_list <- as.mcmc.list(lapply(chains, function(x) as.mcmc(x)))
  
  # Gelman-Rubin
  rhat <- gelman.diag(mcmc_list)
  cat("R-hat:", rhat$psrf[1, 1], "
")
  
  # Effective sample size
  ess <- effectiveSize(mcmc_list)
  cat("ESS:", ess, "
")
  
  # Trace plots
  par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
  for (i in 1:length(chains)) {
    plot(chains[[i]], type = "l",
         main = paste("Chain", i),
         xlab = "Iteration", ylab = "x")
  }
  par(mfrow = c(1, 1))
  
  # Density plot
  par(mfrow = c(1, 1))
  plot(density(unlist(mcmc_list)), main = "Posterior Density")
  curve(target_normal(x), add = TRUE, col = "red", lwd = 2)
}

# Run diagnosis
diagnose_mcmc(chains)

# Exercise 3: Gibbs Sampling

# Gibbs sampler for bivariate Normal
gibbs_bvn <- function(n_samples, mu, sigma, initial = c(0, 0)) {
  rho <- sigma[1, 2] / (sqrt(sigma[1, 1]) * sqrt(sigma[2, 2]))
  sd1 <- sqrt(sigma[1, 1])
  sd2 <- sqrt(sigma[2, 2])
  
  samples <- matrix(0, nrow = n_samples, ncol = 2)
  x <- initial[1]
  y <- initial[2]
  
  for (i in 1:n_samples) {
    # Sample x | y
    mean_x_given_y <- mu[1] + rho * sd1 / sd2 * (y - mu[2])
    var_x_given_y <- sd1^2 * (1 - rho^2)
    x <- rnorm(1, mean = mean_x_given_y, sd = sqrt(var_x_given_y))
    
    # Sample y | x
    mean_y_given_x <- mu[2] + rho * sd2 / sd1 * (x - mu[1])
    var_y_given_x <- sd2^2 * (1 - rho^2)
    y <- rnorm(1, mean = mean_y_given_x, sd = sqrt(var_y_given_x))
    
    samples[i, ] <- c(x, y)
  }
  
  return(samples)
}

# Run Gibbs
mu <- c(0, 0)
sigma <- matrix(c(1, 0.8, 0.8, 1), nrow = 2)
gibbs_samples <- gibbs_bvn(5000, mu, sigma)

# Plot results
par(mfrow = c(2, 2))
plot(gibbs_samples[, 1], type = "l", main = "Gibbs: x trace")
plot(gibbs_samples[, 2], type = "l", main = "Gibbs: y trace")
plot(gibbs_samples[, 1], gibbs_samples[, 2],
     main = "Gibbs: Scatter plot",
     xlab = "x", ylab = "y", pch = 16, cex = 0.5)
hist(gibbs_samples[, 1], probability = TRUE, breaks = 30,
     main = "Gibbs: x marginal")
curve(dnorm(x, mean = mu[1], sd = sqrt(sigma[1, 1])),
      add = TRUE, col = "red", lwd = 2)
par(mfrow = c(1, 1))

# Exercise 4: Gibbs vs Metropolis-Hastings

# Compare Gibbs and MH for bivariate Normal
n <- 5000

# Gibbs
gibbs_samples <- gibbs_bvn(n, mu, sigma)

# MH for bivariate Normal
target_bvn <- function(x) {
  dmvnorm(x, mean = mu, sigma = sigma)
}

# Random walk MH for 2D
metropolis_rw_2d <- function(target, proposal_sd, n_samples,
                             initial_value = c(0, 0)) {
  samples <- matrix(0, nrow = n_samples, ncol = 2)
  x <- initial_value
  accepted <- 0
  
  for (i in 1:n_samples) {
    y <- x + rnorm(2, mean = 0, sd = proposal_sd)
    alpha <- min(1, target(y) / target(x))
    
    if (runif(1) < alpha) {
      x <- y
      accepted <- accepted + 1
    }
    
    samples[i, ] <- x
  }
  
  return(list(samples = samples,
              acceptance_rate = accepted / n_samples))
}

# Run MH
library(mvtnorm)
result_mh <- metropolis_rw_2d(target_bvn, proposal_sd = 0.5, n)

# Compare acceptance rates
cat("Gibbs: 1.0 (always accepts)
")
cat("MH acceptance rate:", result_mh$acceptance_rate, "
")

# Compare effective sample size
gibbs_ess <- effectiveSize(as.mcmc(gibbs_samples))
mh_ess <- effectiveSize(as.mcmc(result_mh$samples))

cat("Gibbs ESS:", gibbs_ess, "
")
cat("MH ESS:", mh_ess, "
")

# 5. Discussion Questions:
# - What does the Gelman-Rubin statistic measure and how is it interpreted?
# It compares between-chain variance to within-chain variance across 
# multiple overdispersed chains. Values close to 1 (typically r_hat < 1.01 or < 1.05) 
# indicate convergence, whereas larger values indicate the chains have not yet mixed.

# - When would you use Gibbs sampling over Metropolis-Hastings?
# When all full conditional distributions have known closed forms that are easy 
# to sample from directly, eliminating the need to design and tune 
# proposal distributions.

# - How does the Gibbs sampler's acceptance rate compare to MH?
# Gibbs sampling is a special case of Metropolis-Hastings with an 
# acceptance rate of 1.0 (every proposal is accepted), whereas general 
# MH rejects a fraction of proposed moves depending on the proposal distribution.

# 6. Challenge Problems:
# 6.1. Implement Gibbs sampling for a 3-variable Normal distribution.
set.seed(123)

gibbs_mvn_3d <- function(n_samples, mu, Sigma, initial = c(0, 0, 0)) {
  samples <- matrix(0, nrow = n_samples, ncol = 3)
  x <- initial
  
  # Precompute conditional parameters for each coordinate i | -i
  cond_coef <- list()
  cond_sd <- numeric(3)
  for (i in 1:3) {
    S_inv <- solve(Sigma[-i, -i])
    cond_coef[[i]] <- Sigma[i, -i, drop = FALSE] %*% S_inv
    cond_sd[i] <- sqrt(as.numeric(Sigma[i, i] - cond_coef[[i]] %*% Sigma[-i, i]))
  }
  
  for (t in 1:n_samples) {
    for (i in 1:3) {
      cond_mean <- mu[i] + as.numeric(cond_coef[[i]] %*% (x[-i] - mu[-i]))
      x[i] <- rnorm(1, mean = cond_mean, sd = cond_sd[i])
    }
    samples[t, ] <- x
  }
  samples
}

mu3 <- c(1, -1, 2)
Sigma3 <- matrix(c(1.0, 0.7, 0.5,
                   0.7, 1.0, 0.6,
                   0.5, 0.6, 1.0), nrow = 3, byrow = TRUE)

s3 <- gibbs_mvn_3d(5000, mu3, Sigma3)
cat("Empirical means:", colMeans(s3), "\n")
print(round(cov(s3), 3))

# 6.2. Compare the convergence of Gibbs and MH for a highly correlated target.
set.seed(123)
sigma_hi <- matrix(c(1, 0.95, 0.95, 1), nrow = 2)
target_hi <- function(x) dmvnorm(x, mean = c(0, 0), sigma = sigma_hi)

gibbs_hi <- gibbs_bvn(5000, c(0, 0), sigma_hi)
mh_hi <- metropolis_rw_2d(target_hi, proposal_sd = 0.4, n_samples = 5000)

cat("High correlation (rho = 0.95):\n")
cat("Gibbs ESS:", effectiveSize(as.mcmc(gibbs_hi)), "\n")
cat("MH ESS:   ", effectiveSize(as.mcmc(mh_hi$samples)),
    "| AR:", mh_hi$acceptance_rate, "\n")

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(gibbs_hi[, 1], type = "l", main = "Gibbs Trace (x)", ylab = "x")
acf(gibbs_hi[, 1], lag.max = 40, main = "Gibbs ACF (x)")
plot(mh_hi$samples[, 1], type = "l", main = "MH Trace (x)", ylab = "x")
acf(mh_hi$samples[, 1], lag.max = 40, main = "MH ACF (x)")
par(mfrow = c(1, 1))

# 6.3. Implement Metropolis-within-Gibbs for a model with no closed-form conditionals.
set.seed(123)

# Target: p(x, y) proportional to exp(-0.5 * (x - y)^2 - y^4 / 4)
# x | y ~ Normal(y, 1) (closed-form Gibbs step)
# y | x proportional to exp(-0.5 * (y - x)^2 - y^4 / 4) (no closed form -> MH step)
log_cond_y <- function(y, x) -0.5 * (y - x)^2 - y^4 / 4

mwg_sampler <- function(n_samples = 10000, prop_sd_y = 1.0) {
  samples <- matrix(0, nrow = n_samples, ncol = 2)
  x <- 0
  y <- 0
  acc_y <- 0
  
  for (i in 1:n_samples) {
    # 1. Exact Gibbs update for x | y
    x <- rnorm(1, mean = y, sd = 1)
    
    # 2. Random-walk MH update for y | x
    y_prop <- rnorm(1, mean = y, sd = prop_sd_y)
    log_alpha <- log_cond_y(y_prop, x) - log_cond_y(y, x)
    if (log(runif(1)) < log_alpha) {
      y <- y_prop
      acc_y <- acc_y + 1
    }
    
    samples[i, ] <- c(x, y)
  }
  list(samples = samples, y_acceptance_rate = acc_y / n_samples)
}

res_mwg <- mwg_sampler(10000)
cat("MH step (y | x) acceptance rate:", res_mwg$y_acceptance_rate, "\n")

par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
plot(res_mwg$samples, pch = 16, cex = 0.4, col = rgb(0, 0, 1, 0.25),
     main = "Metropolis-within-Gibbs Samples", xlab = "x", ylab = "y")
hist(res_mwg$samples[, 2], probability = TRUE, breaks = 40,
     main = "Marginal Distribution of y", xlab = "y", col = "lightblue")
par(mfrow = c(1, 1))