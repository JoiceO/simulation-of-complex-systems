# Lab 6

# Learning Objectives:
# 1. Implement the Acceptance-Rejection Method.
# 2. Implement the Box-Muller method for Normal variates.
# 3. Generate multivariate Normal variates.
# 4. Compare the efficiency of different methods.

install.packages("MASS")
install.packages("microbenchmark")

# Exercise 1: Acceptance-Rejection Method
# Acceptance-Rejection for Beta(2,2)
set.seed(123)

rbeta_custom <- function(n, alpha, beta) {
  # Maximum of Beta(2,2) is 1.5
  M <- 1.5
  x <- numeric(n)
  accepted <- 0
  attempts <- 0
  
  while (accepted < n) {
    u <- runif(1)
    candidate <- runif(1)
    
    acceptance_prob <- dbeta(candidate, alpha, beta) / M
    
    if (u <= acceptance_prob) {
      accepted <- accepted + 1
      x[accepted] <- candidate
    }
    attempts <- attempts + 1
  }
  
  return(list(
    samples = x,
    attempts = attempts,
    acceptance_rate = n / attempts
  ))
}

# Test the generator
n <- 10000
alpha <- 2
beta <- 2

result <- rbeta_custom(n, alpha, beta)
cat("Acceptance rate:", result$acceptance_rate, "
")

# Compare to built-in
hist(result$samples, probability = TRUE, breaks = 30,
     main = "Beta(2,2) via Accept-Reject", col = "lightblue")
curve(dbeta(x, alpha, beta), add = TRUE, col = "red", lwd = 2)

# KS test
ks.test(result$samples, "pbeta", alpha, beta)


# Exercise 2: Acceptance-Rejection for Normal

# Accept-Reject for Normal using Cauchy envelope
rnorm_custom_ar <- function(n) {
  M <- dnorm(0) / dcauchy(0)     # approx 1.52
  x <- numeric(n)
  accepted <- 0
  attempts <- 0
  
  while (accepted < n) {
    u <- runif(1)
    candidate <- rcauchy(1)
    
    acceptance_prob <- dnorm(candidate) / (M * dcauchy(candidate))
    
    if (u <= acceptance_prob) {
      accepted <- accepted + 1
      x[accepted] <- candidate
    }
    attempts <- attempts + 1
  }
  
  return(list(
    samples = x,
    acceptance_rate = n / attempts
  ))
}

# Test
n <- 10000
result <- rnorm_custom_ar(n)
cat("Acceptance rate:", result$acceptance_rate, "
")

hist(result$samples, probability = TRUE, breaks = 30,
     main = "Normal via Accept-Reject", col = "lightblue")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

# Exercise: Apply the Kolmogorov-Smirnov test to investigate the quality of the
# normally distributed samples.


# Exercise 3: Box-Muller Method

# Box-Muller method
rnorm_custom_bm <- function(n) {
  n_pairs <- ceiling(n / 2)
  u1 <- runif(n_pairs)
  u2 <- runif(n_pairs)
  
  z1 <- sqrt(-2 * log(u1)) * cos(2 * pi * u2)
  z2 <- sqrt(-2 * log(u1)) * sin(2 * pi * u2)
  
  z <- c(z1, z2)
  return(z[1:n])
}

# Test
n <- 10000
custom_norm <- rnorm_custom_bm(n)
builtin_norm <- rnorm(n)

# Compare
par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
hist(custom_norm, probability = TRUE, breaks = 30,
     main = "Box-Muller Normal", col = "lightblue")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

hist(builtin_norm, probability = TRUE, breaks = 30,
     main = "Built-in Normal", col = "lightblue")
curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

qqplot(custom_norm, builtin_norm,
       main = "Q-Q Plot: Custom vs Built-in")
abline(0, 1, col = "red", lwd = 2)

# KS test
ks.test(custom_norm, "pnorm")
par(mfrow = c(1, 1))

# Polar method (Marsaglia) - more efficient
rnorm_custom_polar <- function(n) {
  samples <- numeric(n)
  i <- 1
  
  while (i <= n) {
    u1 <- runif(1)
    u2 <- runif(1)
    v1 <- 2 * u1 - 1
    v2 <- 2 * u2 - 1
    s <- v1^2 + v2^2
    
    if (s < 1) {
      z1 <- v1 * sqrt(-2 * log(s) / s)
      z2 <- v2 * sqrt(-2 * log(s) / s)
      
      if (i <= n) {
        samples[i] <- z1
        i <- i + 1
      }
      if (i <= n) {
        samples[i] <- z2
        i <- i + 1
      }
    }
  }
  return(samples)
}

# Compare efficiency
library(microbenchmark)
n <- 10000
microbenchmark(
  box_muller = rnorm_custom_bm(n),
  polar = rnorm_custom_polar(n),
  builtin = rnorm(n),
  times = 10
)


# Exercise 4: Multivariate Normal

# Function to generate multivariate Normal
rmvn_custom <- function(n, mu, Sigma) {
  p <- length(mu)
  L <- chol(Sigma)     # Cholesky decomposition
  Z <- matrix(rnorm(n * p), nrow = p, ncol = n)
  X <- mu + t(L) %*% Z
  return(t(X))
}

# Test
mu <- c(0, 0)
Sigma <- matrix(c(1, 0.8, 0.8, 1), nrow = 2)

n <- 1000
custom_mvn <- rmvn_custom(n, mu, Sigma)
builtin_mvn <- mvrnorm(n, mu, Sigma)

# Compare
par(mfrow = c(1, 2), mar = c(3.5, 3.5, 2, 1))
plot(custom_mvn[, 1], custom_mvn[, 2], pch = 16, cex = 0.5,
     main = "Custom MVN", xlab = "X1", ylab = "X2")
plot(builtin_mvn[, 1], builtin_mvn[, 2], pch = 16, cex = 0.5,
     main = "Built-in MVN", xlab = "X1", ylab = "X2")
par(mfrow = c(1, 1))

# Check correlations
cor(custom_mvn)
cor(builtin_mvn)

# Exercise: Investigate the convergence of the correlation of the built-in and
# the custom generators.


#  Exercise 5: Efficiency Comparison

n <- 10000

microbenchmark(
  accept_reject = rnorm_custom_ar(n),
  box_muller = rnorm_custom_bm(n),
  polar = rnorm_custom_polar(n),
  builtin = rnorm(n),
  times = 10
)

# Quality comparison
set.seed(123)
n <- 10000

ar_samples <- rnorm_custom_ar(n)$samples
bm_samples <- rnorm_custom_bm(n)
polar_samples <- rnorm_custom_polar(n)

# KS tests
ks.test(ar_samples, "pnorm")$p.value
ks.test(bm_samples, "pnorm")$p.value
ks.test(polar_samples, "pnorm")$p.value


# 6.8 Discussion Questions:
# 1.  When would you use Acceptance-Rejection over the Inverse Transform Method?
# When the inverse CDF F^-1^(u) has no closed-form expression or is computationally expensive
# to invert numerically, while the target density f(x) can be evaluated and bounded by M g(x)
# using an easy-to-sample proposal g(x).
# 
# 2.  What are the advantages and disadvantages of the Box-Muller method?
# Advantages: 
#   It is exact, simple to implement, has no rejected draws, and produces two independent 
# standard Normal variates per pair of Uniform draws.
# Disadvantages: It relies on relatively costly transcendental functions 
# (`sin`, `cos`, `log`, `sqrt`) and can exhibit artifacts if paired with low-quality 
# uniform random number generators.
# 
# 3. How does the choice of proposal distribution affect Acceptance-Rejection efficiency?
# The acceptance probability is 1/M, where M = \sup_x f(x)/g(x). A proposal g(x) whose shape 
# and tails closely match the target f(x) minimizes M, yielding a higher acceptance rate and 
# fewer wasted draws.


# 6.9 Challenge Problems:
# 1. Implement Acceptance-Rejection for the Gamma distribution.
rgamma_ar <- function(n, shape, rate = 1) {
  stopifnot(shape >= 1)
  proposal_rate <- rate / shape
  # Maximum of f(x) / g(x) occurs at x = shape / rate
  M <- (shape^shape * exp(-(shape - 1))) / gamma(shape)
  
  x <- numeric(n)
  accepted <- 0
  attempts <- 0
  
  while (accepted < n) {
    u <- runif(1)
    candidate <- rexp(1, rate = proposal_rate)
    acc_prob <- dgamma(candidate, shape, rate) /
      (M * dexp(candidate, rate = proposal_rate))
    
    if (u <= acc_prob) {
      accepted <- accepted + 1
      x[accepted] <- candidate
    }
    attempts <- attempts + 1
  }
  
  list(samples = x, acceptance_rate = n / attempts, theoretical_rate = 1 / M)
}

res_gamma <- rgamma_ar(10000, shape = 2, rate = 1)
cat("Empirical acceptance rate:", res_gamma$acceptance_rate,
    "| Theoretical:", res_gamma$theoretical_rate, "\n")

hist(res_gamma$samples, probability = TRUE, breaks = 40,
     main = "Gamma(2, 1) via Accept-Reject", col = "lightblue", xlab = "x")
curve(dgamma(x, shape = 2, rate = 1), add = TRUE, col = "red", lwd = 2)


### 2. Create a generator for the t-distribution using the Normal-Chi-square relationship
set.seed(123)

rt_custom <- function(n, df) {
  z <- rnorm(n)
  # Chi-square(df) as sum of df squared standard normals
  v <- replicate(n, sum(rnorm(df)^2))
  z / sqrt(v / df)
}

df <- 5
t_samples <- rt_custom(10000, df = df)

hist(t_samples[abs(t_samples) < 8], probability = TRUE, breaks = 50,
     main = paste0("Custom t-distribution (df = ", df, ")"),
     col = "lightblue", xlab = "t", xlim = c(-6, 6))
curve(dt(x, df = df), add = TRUE, col = "red", lwd = 2)
ks.test(t_samples, "pt", df = df)


### 3. Generate samples from a mixture of two Normals and visualize the result
set.seed(123)

rmix_normal <- function(n, p = 0.4, mu1 = -2, sd1 = 1, mu2 = 3, sd2 = 1.5) {
  comp <- rbinom(n, size = 1, prob = p)
  ifelse(comp == 1, rnorm(n, mu1, sd1), rnorm(n, mu2, sd2))
}

mix_samples <- rmix_normal(10000, p = 0.4, mu1 = -2, sd1 = 1, mu2 = 3, sd2 = 1.5)

hist(mix_samples, probability = TRUE, breaks = 50,
     main = "Mixture of Two Normals", col = "lightblue", xlab = "x")
curve(0.4 * dnorm(x, -2, 1) + 0.6 * dnorm(x, 3, 1.5),
      add = TRUE, col = "red", lwd = 2)

