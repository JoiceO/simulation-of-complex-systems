# Lab 8

#Learning Objectives:
# 1. Implement Importance Sampling for rare event estimation.
# 2. Choose appropriate importance functions.
# 3. Compute effective sample size (ESS).
# 4. Diagnose when Importance Sampling fails.

# Exercise 1: Rare Event Estimation
set.seed(123)

# Crude Monte Carlo
estimate_tail_crude <- function(n, threshold = 4) {
  x <- rnorm(n)
  estimate <- mean(x > threshold)
  se <- sqrt(estimate * (1 - estimate) / n)
  return(c(estimate = estimate, se = se))
}

# Importance Sampling with shifted Normal
estimate_tail_is <- function(n, threshold = 4, shift = 3) {
  x <- rnorm(n, mean = shift)
  weights <- dnorm(x) / dnorm(x, mean = shift)
  estimate <- mean((x > threshold) * weights)
  se <- sd((x > threshold) * weights) / sqrt(n)
  return(c(estimate = estimate, se = se))
}

# Compare
n <- 10000
crude <- estimate_tail_crude(n)
is_shift <- estimate_tail_is(n, shift = 3)
is_shift2 <- estimate_tail_is(n, shift = 4)

cat("Crude MC:", crude[1], "SE:", crude[2], "
")
cat("IS (shift=3):", is_shift[1], "SE:", is_shift[2], "
")
cat("IS (shift=4):", is_shift2[1], "SE:", is_shift2[2], "
")

# True value
true_prob <- 1 - pnorm(4)
cat("True probability:", true_prob, "
")

# Variance comparison
n_sims <- 100
n <- 1000

crude_results <- replicate(n_sims, estimate_tail_crude(n)[1])
is_results <- replicate(n_sims, estimate_tail_is(n, shift = 3)[1])
is_results2 <- replicate(n_sims, estimate_tail_is(n, shift = 4)[1])

cat("Crude variance:", var(crude_results), "
")
cat("IS (shift=3) variance:", var(is_results), "
")
cat("IS (shift=4) variance:", var(is_results2), "
")

# Boxplot comparison
boxplot(crude_results, is_results, is_results2,
        names = c("Crude", "IS shift=3", "IS shift=4"),
        main = "Comparison of Methods")
abline(h = true_prob, col = "red", lwd = 2)

# Exercise 2: Effective Sample Size

# Function to compute ESS
compute_ess <- function(weights) {
  sum(weights)^2 / sum(weights^2)
}

# Test different proposals
threshold <- 4
n <- 1000

# Proposal: Normal (mean = 0) - no shift
x1 <- rnorm(n, mean = 0)
weights1 <- dnorm(x1) / dnorm(x1, mean = 0)
ess1 <- compute_ess(weights1)

# Proposal: Normal (mean = 3)
x2 <- rnorm(n, mean = 3)
weights2 <- dnorm(x2) / dnorm(x2, mean = 3)
ess2 <- compute_ess(weights2)

# Proposal: Normal (mean = 5)
x3 <- rnorm(n, mean = 5)
weights3 <- dnorm(x3) / dnorm(x3, mean = 5)
ess3 <- compute_ess(weights3)

cat("ESS (shift=0):", ess1, "ESS/n:", ess1/n, "
")
cat("ESS (shift=3):", ess2, "ESS/n:", ess2/n, "
")
cat("ESS (shift=5):", ess3, "ESS/n:", ess3/n, "
")

# Visualize weights
par(mfrow = c(1, 3))
hist(weights1, breaks = 30, main = "Shift=0", xlab = "Weights")
hist(weights2, breaks = 30, main = "Shift=3", xlab = "Weights")
hist(weights3, breaks = 30, main = "Shift=5", xlab = "Weights")
par(mfrow = c(1, 1))

# Exercise 3: Integral Estimation with IS

# Estimate int_0^inf x^2 e^(-x) dx = 2
integrand <- function(x) x^2 * exp(-x)

# Crude MC (using Exponential(1))
estimate_integral_crude <- function(n) {
  x <- rexp(n, rate = 1)
  estimate <- mean(integrand(x) / dexp(x, rate = 1))
  se <- sd(integrand(x) / dexp(x, rate = 1)) / sqrt(n)
  return(c(estimate = estimate, se = se))
}

# IS with Exponential(0.5)
estimate_integral_is <- function(n, rate = 0.5) {
  x <- rexp(n, rate = rate)
  weights <- dexp(x, rate = 1) / dexp(x, rate = rate)
  estimate <- mean(integrand(x) * weights)
  se <- sd(integrand(x) * weights) / sqrt(n)
  return(c(estimate = estimate, se = se))
}

# Compare
n <- 10000
crude <- estimate_integral_crude(n)
is1 <- estimate_integral_is(n, rate = 0.5)
is2 <- estimate_integral_is(n, rate = 0.3)

cat("Crude MC:", crude[1], "SE:", crude[2], "
")
cat("IS (rate=0.5):", is1[1], "SE:", is1[2], "
")
cat("IS (rate=0.3):", is2[1], "SE:", is2[2], "
")

# True value: 2
cat("True value: 2
")

# Variance comparison
n_sims <- 100
n <- 1000

crude_results <- replicate(n_sims, estimate_integral_crude(n)[1])
is_results1 <- replicate(n_sims, estimate_integral_is(n, rate = 0.5)[1])
is_results2 <- replicate(n_sims, estimate_integral_is(n, rate = 0.3)[1])

cat("Crude variance:", var(crude_results), "
")
cat("IS (rate=0.5) variance:", var(is_results1), "
")
cat("IS (rate=0.3) variance:", var(is_results2), "
")

# Exercise 4: Choosing Importance Functions

# Function to test different proposals
test_is <- function(n, threshold = 4, shifts = seq(2, 6, by = 0.5)) {
  results <- data.frame(
    shift = shifts,
    estimate = numeric(length(shifts)),
    se = numeric(length(shifts)),
    ess = numeric(length(shifts))
  )
  
  for (i in 1:length(shifts)) {
    shift <- shifts[i]
    x <- rnorm(n, mean = shift)
    weights <- dnorm(x) / dnorm(x, mean = shift)
    indicator <- as.numeric(x > threshold)
    
    estimate <- mean(indicator * weights)
    se <- sd(indicator * weights) / sqrt(n)
    ess <- compute_ess(weights)
    
    results[i, c("estimate", "se", "ess")] <- c(estimate, se, ess)
  }
  return(results)
}

# Run test
n <- 1000
shifts <- seq(2, 6, by = 0.5)
results <- test_is(n, shifts = shifts)

# Plot results
par(mfrow = c(2, 2))
plot(results$shift, results$estimate, type = "b",
     xlab = "Shift", ylab = "Estimate", main = "Estimate vs Shift")
abline(h = true_prob, col = "red", lwd = 2)

plot(results$shift, results$se, type = "b",
     xlab = "Shift", ylab = "Standard Error", main = "SE vs Shift")

plot(results$shift, results$ess / n, type = "b",
     xlab = "Shift", ylab = "ESS / n", main = "ESS vs Shift")

plot(results$shift, results$se * sqrt(results$ess / n), type = "b",
     xlab = "Shift", ylab = "Adjusted SE", main = "Adjusted SE vs Shift")
par(mfrow = c(1, 1))

# 5. Discussion Questions:
# - How does the choice of importance function affect the variance of the estimate?
# Choosing a proposal q(x) that concentrates probability mass where 
# |h(x)| f(x) is largest substantially reduces variance, whereas a 
# mismatched proposal can produce extreme weights and inflate variance 
# (potentially to infinity).

# - What is the effective sample size and why is it important?
#   Effective Sample Size (ESS = (sum w_i^2 sum w_i2) approximates the 
# number of independent draws from the target distribution equivalent to 
# the weighted sample. A low ESS warns of weight degeneracy, where a few 
# samples dominate the estimate.

# - When would you choose a proposal distribution with heavier tails?
# When the target distribution has heavy tails or unbounded support, a 
# heavier-tailed proposal ensures the importance weight ratio f(x)/q(x)
# remains bounded in the tails, guaranteeing finite estimator variance.

## 6 Challenge Problems


### 6.1. Estimate P(X > 5) for X sim Exp(1) using IS with different proposals
set.seed(123)
n <- 10000
true_exp_tail <- exp(-5)

# Proposal 1: Exp(rate = 0.2)
x1 <- rexp(n, rate = 0.2)
w1 <- dexp(x1, rate = 1) / dexp(x1, rate = 0.2)
est1 <- mean((x1 > 5) * w1)
se1 <- sd((x1 > 5) * w1) / sqrt(n)

# Proposal 2: Exp(rate = 0.5)
x2 <- rexp(n, rate = 0.5)
w2 <- dexp(x2, rate = 1) / dexp(x2, rate = 0.5)
est2 <- mean((x2 > 5) * w2)
se2 <- sd((x2 > 5) * w2) / sqrt(n)

# Proposal 3: Shifted Exp(1) starting at 5 (optimal zero-variance proposal)
x3 <- 5 + rexp(n, rate = 1)
w3 <- dexp(x3, rate = 1) / dexp(x3 - 5, rate = 1)
est3 <- mean(w3)
se3 <- sd(w3) / sqrt(n)

data.frame(
  Proposal = c("Exp(0.2)", "Exp(0.5)", "Shifted Exp(1)+5", "True"),
  Estimate = c(est1, est2, est3, true_exp_tail),
  SE = c(se1, se2, se3, 0)
)

### 2. Automatically select the optimal shift for a Normal proposal
set.seed(123)

find_optimal_shift <- function(threshold = 4, n_pilot = 10000) {
  # Minimize second moment E_q[ I(X > threshold) * (f(X)/q(X))^2 ]
  # Use common random numbers for smooth objective
  z <- rnorm(n_pilot)
  obj <- function(shift) {
    x <- z + shift
    w <- dnorm(x) / dnorm(x, mean = shift)
    mean(((x > threshold) * w)^2)
  }
  opt <- optimize(obj, interval = c(threshold - 1, threshold + 3))
  list(optimal_shift = opt$minimum, min_second_moment = opt$objective)
}

opt_res <- find_optimal_shift(threshold = 4)
cat("Optimal shift for P(Z > 4):", opt_res$optimal_shift, "\n")

est_opt <- estimate_tail_is(10000, threshold = 4, shift = opt_res$optimal_shift)
cat("IS estimate at optimal shift:", est_opt["estimate"], "SE:", est_opt["se"], "\n")


### 3. Estimate $\int_0^\infty \frac{1}{1 + x^2} dx$ using IS with a Cauchy proposal
set.seed(123)
n <- 10000
h <- function(x) 1 / (1 + x^2)

# Half-Cauchy(scale = 2) proposal on (0, inf): density q(x) = 2 * dcauchy(x, scale = 2)
x_c2 <- abs(rcauchy(n, location = 0, scale = 2))
q_c2 <- 2 * dcauchy(x_c2, location = 0, scale = 2)
vals_c2 <- h(x_c2) / q_c2

cat("IS estimate (Half-Cauchy scale=2):", mean(vals_c2),
    "SE:", sd(vals_c2) / sqrt(n), "\n")
cat("True value (pi/2):", pi / 2, "\n")

