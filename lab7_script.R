# Lab 7

# Learning Objectives:
# 1. Implement Monte Carlo integration for 1D integrals.
# 2. Compute Monte Carlo standard errors and confidence intervals.
# 3. Compare hit-or-miss and crude Monte Carlo.
# 4. Visualize convergence of Monte Carlo estimates.

# Exercise 1: Estimating Pi
set.seed(123)

# Hit-or-miss method
estimate_pi_hitmiss <- function(n) {
  x <- runif(n)
  y <- runif(n)
  hits <- sum(x^2 + y^2 <= 1)
  pi_est <- 4 * hits / n
  se <- 4 * sqrt(mean(x^2 + y^2 <= 1) * (1 - mean(x^2 + y^2 <= 1)) / n)
  return(c(estimate = pi_est, se = se))
}

# Crude Monte Carlo
estimate_pi_crude <- function(n) {
  x <- runif(n)
  g <- 4 * sqrt(1 - x^2)
  pi_est <- mean(g)
  se <- sd(g) / sqrt(n)
  return(c(estimate = pi_est, se = se))
}

# Compare methods
n <- 10000
hitmiss <- estimate_pi_hitmiss(n)
crude <- estimate_pi_crude(n)

cat("Hit-or-miss:", hitmiss[1], "SE:", hitmiss[2], "
")
cat("Crude MC:", crude[1], "SE:", crude[2], "
")

# Convergence analysis
n_values <- seq(100, 10000, by = 100)
pi_estimates_crude <- sapply(n_values, function(n) {
  estimate_pi_crude(n)[1]
})

plot(n_values, pi_estimates_crude, type = "l",
     xlab = "Sample Size", ylab = "Estimate of pi",
     main = "Convergence of Monte Carlo Estimate")
abline(h = pi, col = "red", lwd = 2)
legend("topright", legend = "True pi", col = "red", lwd = 2)


# Exercise 2: 1D Integrals

# Generic MC integration function
mc_integral <- function(f, a, b, n) {
  x <- runif(n, min = a, max = b)
  g <- f(x)
  estimate <- (b - a) * mean(g)
  se <- (b - a) * sd(g) / sqrt(n)
  return(c(estimate = estimate, se = se))
}

# Test functions
f1 <- function(x) exp(-x^2)
f2 <- function(x) sin(10*x) * exp(-x)
f3 <- function(x) 1 / (1 + x^2)

# True values
true1 <- integrate(f1, 0, 1)$value
true2 <- integrate(f2, 0, 1)$value
true3 <- integrate(f3, 0, 1)$value

# MC estimates
n <- 10000
result1 <- mc_integral(f1, 0, 1, n)
result2 <- mc_integral(f2, 0, 1, n)
result3 <- mc_integral(f3, 0, 1, n)

cat("int_0^1 e^(-x^2) dx:", result1[1], "SE:", result1[2], "True:", true1, "
")
cat("int_0^1 sin(10x)e^(-x) dx:", result2[1], "SE:", result2[2], "True:", true2, "
")
cat("int_0^1 1/(1+x^2) dx:", result3[1], "SE:", result3[2], "True:", true3, "
")

# Convergence plot for one integral
n_values <- seq(100, 50000, by = 100)
estimates <- sapply(n_values, function(n) mc_integral(f1, 0, 1, n)[1])
ses <- sapply(n_values, function(n) mc_integral(f1, 0, 1, n)[2])

par(mfrow = c(2, 1), mar = c(3.5, 3.5, 2, 1))
plot(n_values, estimates, type = "l",
     xlab = "n", ylab = "Estimate",
     main = "Convergence of MC Estimate")
abline(h = true1, col = "red", lwd = 2)

plot(n_values, ses, type = "l",
     xlab = "n", ylab = "Standard Error",
     main = "Standard Error vs n")
par(mfrow = c(1, 1))


#  Exercise 3: Multidimensional Integration
# Multidimensional integral
mc_integral_md <- function(f, n, d, a = 0, b = 1) {
  X <- matrix(runif(n * d, min = a, max = b), nrow = n, ncol = d)
  g <- apply(X, 1, f)
  estimate <- (b - a)^d * mean(g)
  se <- (b - a)^d * sd(g) / sqrt(n)
  return(c(estimate = estimate, se = se))
}

# Function: exp(-||x||^2)
f_md <- function(x) exp(-sum(x^2))

# True value for d=1: sqrt(pi) * erf(1) / 2 approx 0.7468
# For higher dimensions, use product of 1D integrals

dims <- c(1, 2, 3, 5)
n <- 10000

for (d in dims) {
  result <- mc_integral_md(f_md, n, d)
  cat("d =", d, ":", result[1], "SE:", result[2], "
")
}

# Compare grid vs MC for high dimensions
d <- 5

# Grid method (very slow for high dimensions)
grid_points <- 5^d     # 3125 points
grid_x <- as.matrix(expand.grid(rep(list(seq(0, 1, length.out = 5)), d)))
grid_estimate <- mean(apply(grid_x, 1, f_md))
cat("Grid estimate (d=5):", grid_estimate, "
")

# MC method
mc_estimate <- mc_integral_md(f_md, 10000, d)
cat("MC estimate (d=5):", mc_estimate[1], "SE:", mc_estimate[2], "
")


# Exercise 4: Confidence Intervals
# Function with confidence intervals
mc_integral_ci <- function(f, a, b, n, alpha = 0.05) {
  x <- runif(n, min = a, max = b)
  g <- f(x)
  estimate <- (b - a) * mean(g)
  se <- (b - a) * sd(g) / sqrt(n)
  z <- qnorm(1 - alpha/2)
  ci <- c(estimate - z * se, estimate + z * se)
  return(list(estimate = estimate, se = se, ci = ci))
}

# Test
result <- mc_integral_ci(f1, 0, 1, 10000)
cat("Estimate:", result$estimate, "
")
cat("SE:", result$se, "
")
cat("95% CI:", result$ci, "
")

# Coverage probability
n_sims <- 100
n <- 1000
alpha <- 0.05

coverage <- sapply(1:n_sims, function(i) {
  result <- mc_integral_ci(f1, 0, 1, n)
  result$ci[1] <= true1 & result$ci[2] >= true1
})

cat("Coverage probability:", mean(coverage), "
")

# 5. Discussion Questions:
# - How does the choice of Monte Carlo method affect the variance of the estimate?
# Methods that average smooth function evaluations (such as crude Monte Carlo) typically achieve 
# much lower variance than indicator-based approaches (such as hit-or-miss) for the same sample size 
# n, producing narrower confidence intervals.

# - Why is Monte Carlo integration particularly attractive for high-dimensional problems?
# Its standard error decays at rate O(n^-1/2) independent of dimension $, whereas deterministic 
# grid-based quadrature suffers from the curse of dimensionality, requiring k^d evaluations.

# - What is the relationship between sample size and standard error?
# The standard error scales inversely with the square root of the sample size (SE = sqrt n of sigma), meaning that 
# cutting the standard error by a factor of 10 requires increasing n by a factor of 100.


# 6. Challenge Problems:
# 1. Estimate int_0^1 sin(20x) e^(-x^2) dx and determine the sample size needed
set.seed(123)
f_ch1 <- function(x) sin(20 * x) * exp(-x^2)
true_ch1 <- integrate(f_ch1, 0, 1)$value

# Pilot run to estimate standard deviation
pilot_n <- 10000
pilot_x <- runif(pilot_n)
sigma_hat <- sd(f_ch1(pilot_x))

target_se <- 0.001
n_needed <- ceiling((sigma_hat / target_se)^2)
cat("Estimated sigma:", sigma_hat, "\n")
cat("Sample size needed for SE = 0.001:", n_needed, "\n")

res_ch1 <- mc_integral(f_ch1, 0, 1, n_needed)
cat("MC Estimate:", res_ch1["estimate"], "SE:", res_ch1["se"], "True:", true_ch1, "\n")

### 2. Compare the efficiency of hit-or-miss and crude MC for estimating $\pi$
set.seed(123)
n_reps <- 500
n_sample <- 1000

hm_ests <- replicate(n_reps, estimate_pi_hitmiss(n_sample)["estimate"])
cr_ests <- replicate(n_reps, estimate_pi_crude(n_sample)["estimate"])

var_hm <- var(hm_ests)
var_cr <- var(cr_ests)

cat("Hit-or-miss variance:", var_hm, "\n")
cat("Crude MC variance:", var_cr, "\n")
cat("Relative efficiency (Var_HM / Var_Crude):", var_hm / var_cr, "\n")


### 3. Estimate the volume of a 10-dimensional unit ball using Monte Carlo
set.seed(123)
d <- 10
n <- 200000

# Sample uniformly in [-1, 1]^10
X <- matrix(runif(n * d, min = -1, max = 1), nrow = n, ncol = d)
inside <- rowSums(X^2) <= 1

vol_cube <- 2^d
vol_est <- vol_cube * mean(inside)
vol_se <- vol_cube * sd(inside) / sqrt(n)
vol_true <- pi^(d / 2) / gamma(d / 2 + 1)

cat("Estimated 10D unit ball volume:", vol_est, "SE:", vol_se, "\n")
cat("True 10D unit ball volume:", vol_true, "\n")

