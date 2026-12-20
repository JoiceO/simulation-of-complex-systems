# Lab 9

#Learning Objectives:
# 1. Apply the bootstrap to estimate standard errors.
# 2. Compute bootstrap confidence intervals.
# 3. Use Monte Carlo diagnostics to assess convergence.

library(boot)

# Exercise 1: Nonparametric Bootstrap
set.seed(123)

data(iris)

# Bootstrap for mean
boot_mean <- function(data, indices) {
  mean(data[indices])
}

# Bootstrap for correlation
boot_cor <- function(data, indices) {
  d <- data[indices, ]
  cor(d$Sepal.Length, d$Petal.Length)
}

# Run bootstrap
boot_out_mean <- boot(iris$Sepal.Length, boot_mean, R = 1000)
boot_out_cor <- boot(iris, boot_cor, R = 1000)

# Results
boot_out_mean
boot_out_cor

# Bootstrap standard errors
cat("SE of mean:", sd(boot_out_mean$t), "
")
cat("SE of correlation:", sd(boot_out_cor$t), "
")

# Histogram of bootstrap distribution
hist(boot_out_mean$t, probability = TRUE, breaks = 30,
     main = "Bootstrap Distribution of Mean",
     xlab = "Mean")
abline(v = mean(iris$Sepal.Length), col = "red", lwd = 2)

# Exercise 2: Bootstrap Confidence Intervals

# Percentile CI
percentile_ci <- function(boot_out, alpha = 0.05) {
  quantile(boot_out$t, c(alpha/2, 1 - alpha/2))
}

# Basic bootstrap CI
basic_ci <- function(boot_out, alpha = 0.05) {
  theta_hat <- boot_out$t0
  quantiles <- quantile(boot_out$t, c(alpha/2, 1 - alpha/2))
  c(2 * theta_hat - quantiles[2], 2 * theta_hat - quantiles[1])
}

# Using boot package
boot.ci(boot_out_mean, type = "perc")
boot.ci(boot_out_mean, type = "basic")
boot.ci(boot_out_mean, type = "bca")

# Compare to asymptotic CI
theta_hat <- mean(iris$Sepal.Length)
se_hat <- sd(iris$Sepal.Length) / sqrt(length(iris$Sepal.Length))
asymptotic_ci <- theta_hat + c(-1.96, 1.96) * se_hat
cat("Asymptotic CI:", asymptotic_ci, "
")

# Plot
hist(boot_out_mean$t, probability = TRUE, breaks = 30,
     main = "Bootstrap Distribution of Mean",
     xlab = "Mean")
abline(v = theta_hat, col = "red", lwd = 2, lty = 2)
abline(v = percentile_ci(boot_out_mean), col = "blue", lwd = 2)
legend("topright", legend = c("Original", "CI"),
       col = c("red", "blue"), lwd = 2, lty = c(2, 1))

# Exercise 3: Parametric Bootstrap
# Parametric bootstrap
parametric_boot <- function(data, statistic, R = 1000,
                            fit_params = NULL) {
  if (is.null(fit_params)) {
    fit_params <- list(mean = mean(data), sd = sd(data))
  }
  
  boot_stats <- replicate(R, {
    # Generate from estimated distribution
    boot_data <- rnorm(length(data),
                       mean = fit_params$mean,
                       sd = fit_params$sd)
    statistic(boot_data)
  })
  
  return(list(
    t0 = statistic(data),
    t = boot_stats,
    se = sd(boot_stats)
  ))
}

# Test
boot_out_param <- parametric_boot(iris$Sepal.Length, boot_mean, R = 1000)

# Compare to nonparametric
cat("Parametric SE:", boot_out_param$se, "
")
cat("Nonparametric SE:", sd(boot_out_mean$t), "
")

# Exercise 4: Monte Carlo Diagnostics
# Note: mc_integral and f1 were defined in Lab 7 (included below if not loaded)
if (!exists("mc_integral")) {
  mc_integral <- function(f, a, b, n) {
    x <- runif(n, min = a, max = b)
    g <- f(x)
    estimate <- (b - a) * mean(g)
    se <- (b - a) * sd(g) / sqrt(n)
    return(c(estimate = estimate, se = se))
  }
}
if (!exists("f1")) {
  f1 <- function(x) exp(-x^2)
}

# Function to monitor convergence
monitor_convergence <- function(f, n_max = 10000, n_interval = 100) {
  estimates <- numeric()
  ses <- numeric()
  
  for (n in seq(100, n_max, by = n_interval)) {
    result <- mc_integral(f, 0, 1, n)
    estimates <- c(estimates, result[1])
    ses <- c(ses, result[2])
  }
  
  n_values <- seq(100, n_max, by = n_interval)
  true_val <- integrate(f, 0, 1)$value
  
  # Plot
  par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
  
  plot(n_values, estimates, type = "l",
       xlab = "n", ylab = "Estimate", main = "Convergence")
  abline(h = true_val, col = "red", lwd = 2)
  
  plot(n_values, ses, type = "l",
       xlab = "n", ylab = "Standard Error", main = "Standard Error")
  
  # Variance of estimates (rolling)
  var_estimates <- sapply(seq_along(estimates), function(i) {
    if (i < 3) return(NA)
    var(estimates[1:i])
  })
  
  plot(n_values, var_estimates, type = "l",
       xlab = "n", ylab = "Variance of Estimates",
       main = "Variance of Rolling Estimates")
  
  # Effective sample size
  ess_values <- 1 / (ses / sd(estimates, na.rm = TRUE))^2
  plot(n_values, ess_values, type = "l",
       xlab = "n", ylab = "ESS", main = "Effective Sample Size")
  
  par(mfrow = c(1, 1))
}

# Test
monitor_convergence(f1, n_max = 10000)

# 5. Discussion Questions:
# - What is the difference between parametric and nonparametric bootstrap?
# Nonparametric bootstrap resamples directly from the observed data without assuming a specific distribution, 
# whereas parametric bootstrap fits a parametric model to the data and draws new samples from that fitted distribution.

# - When would you prefer bootstrap confidence intervals over asymptotic intervals?
#When the sample size is small, the sampling distribution is skewed or non-normal, or the target statistic is complex and lacks a simple closed-form standard error.

# - How can Monte Carlo diagnostics help decide when to stop a simulation?
# Monitoring the running estimate, Monte Carlo standard error (MCSE), 
# rolling variance, and ESS shows when the estimate has stabilized and 
# reached the desired precision threshold.


# 6. Challenge Problems:
# 6.1. Bootstrap the median of the iris data and compute confidence intervals.
set.seed(123)
boot_median <- function(data, indices) median(data[indices])

boot_med_out <- boot(iris$Sepal.Length, boot_median, R = 2000)
boot_med_out
boot.ci(boot_med_out, type = c("perc", "basic", "bca"))

# 6.2. Compare bootstrap and asymptotic confidence intervals for a complex statistic.
set.seed(123)

# Correlation between Sepal.Length and Petal.Length
r_hat <- cor(iris$Sepal.Length, iris$Petal.Length)
n_iris <- nrow(iris)

# Asymptotic 95% CI via Fisher's z-transformation
z_hat <- atanh(r_hat)
se_z <- 1 / sqrt(n_iris - 3)
asymp_cor_ci <- tanh(z_hat + c(-1.96, 1.96) * se_z)

# Bootstrap 95% CI (percentile and BCa)
boot_cor_out <- boot(iris, boot_cor, R = 2000)
ci_boot <- boot.ci(boot_cor_out, type = c("perc", "bca"))

cat("Observed correlation:", r_hat, "\n")
cat("Asymptotic 95% CI (Fisher z):", asymp_cor_ci, "\n")
cat("Bootstrap Percentile 95% CI:", ci_boot$percent[4:5], "\n")
cat("Bootstrap BCa 95% CI:", ci_boot$bca[4:5], "\n")


# 6.3. Create a function that automatically determines the sample size needed for a given precision.
set.seed(123)

mc_auto_precision <- function(f, a = 0, b = 1, target_se = 0.001,
                              batch_size = 1000, max_n = 1e6) {
  vals <- numeric(0)
  n_total <- 0
  se <- Inf
  
  while (se > target_se && n_total < max_n) {
    x_new <- runif(batch_size, min = a, max = b)
    vals <- c(vals, (b - a) * f(x_new))
    n_total <- length(vals)
    se <- sd(vals) / sqrt(n_total)
  }
  
  list(estimate = mean(vals), se = se, n_used = n_total)
}

res_auto <- mc_auto_precision(f1, a = 0, b = 1, target_se = 0.001)
cat("Estimate:", res_auto$estimate, "| SE:", res_auto$se,
    "| n used:", res_auto$n_used, "\n")