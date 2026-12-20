# Lab 11

#Learning Objectives:
# 1. Implement the Metropolis-Hastings algorithm.
# 2. Tune proposal distributions.
# 3. Diagnose acceptance rates and mixing.

# Exercise 1: Random Walk Metropolis
set.seed(123)

# Target distribution (un-normalized is fine)
target <- function(x) dnorm(x, mean = 0, sd = 1)

# Random Walk Metropolis
metropolis_rw <- function(target, proposal_sd, n_samples,
                          initial_value = 0) {
  samples <- numeric(n_samples)
  x <- initial_value
  accepted <- 0
  
  for (i in 1:n_samples) {
    # Propose
    y <- rnorm(1, mean = x, sd = proposal_sd)
    
    # Acceptance ratio (symmetric proposal)
    alpha <- min(1, target(y) / target(x))
    
    # Accept or reject
    if (runif(1) < alpha) {
      x <- y
      accepted <- accepted + 1
    }
    
    samples[i] <- x
  }
  
  return(list(
    samples = samples,
    acceptance_rate = accepted / n_samples
  ))
}

# Run with different proposal variances
n <- 10000
sd_values <- c(0.1, 0.5, 1, 3)

par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
for (sd in sd_values) {
  result <- metropolis_rw(target, proposal_sd = sd,
                          n_samples = n)
  cat("SD =", sd, "Acceptance rate:", result$acceptance_rate, "
")
  
  hist(result$samples, probability = TRUE, breaks = 50,
       main = paste("SD =", sd), xlim = c(-4, 4))
  curve(dnorm(x), add = TRUE, col = "red", lwd = 2)
}
par(mfrow = c(1, 1))

# Exercise 2: Trace Plots and Autocorrelation

# Run MH with different proposal variances
sd_values <- c(0.1, 0.5, 1, 3)
n <- 5000

par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
for (sd in sd_values) {
  result <- metropolis_rw(target, proposal_sd = sd,
                          n_samples = n)
  
  # Trace plot
  plot(result$samples, type = "l",
       main = paste("SD =", sd, "AR:", round(result$acceptance_rate, 3)),
       xlab = "Iteration", ylab = "x", col = "blue")
  
  # Autocorrelation
  acf(result$samples, lag.max = 20, main = "")
}
par(mfrow = c(1, 1))

# Exercise 3: Bimodal Target

# Bimodal target
target_bimodal <- function(x) {
  0.5 * dnorm(x, mean = -3, sd = 1) +
  0.5 * dnorm(x, mean = 3, sd = 1)
}

# Run with different proposal variances
sd_values <- c(0.5, 1, 3, 5)
n <- 10000

par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
for (sd in sd_values) {
  result <- metropolis_rw(target_bimodal, proposal_sd = sd,
                          n_samples = n)
  cat("SD =", sd, "Acceptance rate:", result$acceptance_rate, "
")
  
  hist(result$samples, probability = TRUE, breaks = 50,
       main = paste("SD =", sd), xlim = c(-6, 6))
  curve(target_bimodal(x), add = TRUE, col = "red", lwd = 2)
}
par(mfrow = c(1, 1))

# Trace plot for best proposal
result_best <- metropolis_rw(target_bimodal, proposal_sd = 3,
                             n_samples = 10000)
plot(result_best$samples, type = "l",
     main = "Trace Plot - Bimodal Target",
     xlab = "Iteration", ylab = "x")

# Exercise 4: Independent Metropolis

# Independent Metropolis-Hastings
metropolis_independent <- function(target, proposal_r, proposal_d,
                                   n_samples, initial_value = 0) {
  samples <- numeric(n_samples)
  x <- initial_value
  accepted <- 0
  
  for (i in 1:n_samples) {
    # Propose from independent distribution
    y <- proposal_r(1)
    
    # Acceptance ratio (asymmetric proposal)
    alpha <- min(1, (target(y) * proposal_d(x)) /
                    (target(x) * proposal_d(y)))
    
    if (runif(1) < alpha) {
      x <- y
      accepted <- accepted + 1
    }
    
    samples[i] <- x
  }
  
  return(list(
    samples = samples,
    acceptance_rate = accepted / n_samples
  ))
}

# Independent proposal: Normal with large variance
proposal_r <- function(n) rnorm(n, mean = 0, sd = 5)
proposal_d <- function(x) dnorm(x, mean = 0, sd = 5)

result_ind <- metropolis_independent(target_bimodal,
                                     proposal_r, proposal_d,
                                     n_samples = 10000)
cat("Independent MH acceptance rate:", result_ind$acceptance_rate, "
")

hist(result_ind$samples, probability = TRUE, breaks = 50,
     main = "Independent MH", xlim = c(-6, 6))
curve(target_bimodal(x), add = TRUE, col = "red", lwd = 2)

# Exercise 5: Tuning for Optimal Acceptance

# Function to explore acceptance rates
explore_acceptance <- function(target, sd_values, n = 1000) {
  rates <- numeric(length(sd_values))
  
  for (i in 1:length(sd_values)) {
    result <- metropolis_rw(target, proposal_sd = sd_values[i],
                            n_samples = n)
    rates[i] <- result$acceptance_rate
  }
  return(rates)
}

# For Normal target
sd_values <- seq(0.1, 5, by = 0.1)
rates_normal <- explore_acceptance(target, sd_values)

plot(sd_values, rates_normal, type = "l",
     xlab = "Proposal SD", ylab = "Acceptance Rate",
     main = "Acceptance Rate vs Proposal Variance")
abline(h = 0.5, col = "red", lty = 2)
abline(v = sd_values[which.min(abs(rates_normal - 0.5))],
       col = "blue", lty = 2)

# For bimodal target
rates_bimodal <- explore_acceptance(target_bimodal, sd_values)

plot(sd_values, rates_bimodal, type = "l",
     xlab = "Proposal SD", ylab = "Acceptance Rate",
     main = "Bimodal Target")
abline(h = 0.3, col = "red", lty = 2)

# 6. Discussion Questions:
# - How does the proposal variance affect the acceptance rate and mixing?
# A very small proposal variance yields a high acceptance rate but tiny 
# steps (slow mixing and high autocorrelation). A very large proposal 
# variance jumps into low-density regions, causing frequent rejections 
# and a sticky chain.

# - What is the trade-off between acceptance rate and mixing?
# Maximizing acceptance rate does not maximize mixing; optimal exploration 
# occurs at an intermediate acceptance rate (roughly 44% in 1D and ~23.4% in high dimensions) 
# that balances step size against acceptance probability.

# - How would you choose a proposal distribution for a high-dimensional target?
# Use a multivariate proposal whose covariance approximates the target's 
# correlation structure (e.g., adaptive MH), update blocks/coordinates 
# sequentially (Gibbs or Metropolis-within-Gibbs), or use gradient-informed 
# proposals such as HMC or MALA.

# 7. Challenge Problems:
# 7.1. Implement MH for a 2D Normal target with correlated components.
set.seed(123)

# Un-normalized 2D Normal density with mean (0,0), var 1, correlation rho
target_bvn_unnorm <- function(x, rho = 0.8) {
  exp(-(x[1]^2 - 2 * rho * x[1] * x[2] + x[2]^2) / (2 * (1 - rho^2)))
}

mh_2d <- function(n_samples = 10000, proposal_sd = 0.8, rho = 0.8) {
  samples <- matrix(0, nrow = n_samples, ncol = 2)
  x <- c(0, 0)
  accepted <- 0
  for (i in 1:n_samples) {
    y <- x + rnorm(2, 0, proposal_sd)
    alpha <- min(1, target_bvn_unnorm(y, rho) / target_bvn_unnorm(x, rho))
    if (runif(1) < alpha) {
      x <- y
      accepted <- accepted + 1
    }
    samples[i, ] <- x
  }
  list(samples = samples, acceptance_rate = accepted / n_samples)
}

res_2d <- mh_2d(10000, proposal_sd = 0.8, rho = 0.8)
cat("2D MH acceptance rate:", res_2d$acceptance_rate, "\n")
cat("Empirical correlation:", cor(res_2d$samples)[1, 2], "\n")

plot(res_2d$samples, pch = 16, cex = 0.4, col = rgb(0, 0, 1, 0.3),
     main = "2D Correlated Normal via MH (rho = 0.8)", xlab = "X1", ylab = "X2")


# 7.2. Use a Cauchy proposal instead of Normal and compare performance.
set.seed(123)

metropolis_cauchy <- function(target, proposal_scale, n_samples, initial_value = 0) {
  samples <- numeric(n_samples)
  x <- initial_value
  accepted <- 0
  for (i in 1:n_samples) {
    y <- x + rcauchy(1, location = 0, scale = proposal_scale)
    alpha <- min(1, target(y) / target(x))
    if (runif(1) < alpha) {
      x <- y
      accepted <- accepted + 1
    }
    samples[i] <- x
  }
  list(samples = samples, acceptance_rate = accepted / n_samples)
}

res_norm_p <- metropolis_rw(target_bimodal, proposal_sd = 2, n_samples = 10000)
res_cauc_p <- metropolis_cauchy(target_bimodal, proposal_scale = 2, n_samples = 10000)

cat("Normal proposal AR:", res_norm_p$acceptance_rate,
    "| Cauchy proposal AR:", res_cauc_p$acceptance_rate, "\n")

par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
acf(res_norm_p$samples, lag.max = 30, main = "ACF: Normal Proposal")
acf(res_cauc_p$samples, lag.max = 30, main = "ACF: Cauchy Proposal")
par(mfrow = c(1, 1))

# 7.3. Implement automatic tuning of the proposal variance.
set.seed(123)

metropolis_adaptive <- function(target, n_samples = 10000, burn_in = 2000,
                                target_ar = 0.44, adapt_every = 100,
                                init_sd = 0.5) {
  proposal_sd <- init_sd
  x <- 0
  samples <- numeric(n_samples)
  acc_batch <- 0
  acc_post <- 0
  
  # Adaptive warm-up phase
  for (i in 1:burn_in) {
    y <- rnorm(1, x, proposal_sd)
    if (runif(1) < min(1, target(y) / target(x))) {
      x <- y
      acc_batch <- acc_batch + 1
    }
    if (i %% adapt_every == 0) {
      ar <- acc_batch / adapt_every
      proposal_sd <- proposal_sd * exp(0.5 * (ar - target_ar))
      acc_batch <- 0
    }
  }
  
  # Fixed-proposal sampling phase
  for (i in 1:n_samples) {
    y <- rnorm(1, x, proposal_sd)
    if (runif(1) < min(1, target(y) / target(x))) {
      x <- y
      acc_post <- acc_post + 1
    }
    samples[i] <- x
  }
  
  list(samples = samples, tuned_sd = proposal_sd,
       acceptance_rate = acc_post / n_samples)
}

res_tuned <- metropolis_adaptive(target)
cat("Tuned proposal SD:", res_tuned$tuned_sd,
    "| Post-tuning acceptance rate:", res_tuned$acceptance_rate, "\n")