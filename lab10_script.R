#  Lab 10

#Learning Objectives:
# 1. Simulate discrete-time Markov chains.
# 2. Compute stationary distributions.
# 3. Visualize convergence to stationarity.

#  Exercise 1: 2-State Markov Chain
set.seed(123)

# Define transition matrix (Weather: Rainy/Sunny)
P <- matrix(c(0.7, 0.3,     # Rainy -> Rainy, Sunny
              0.4, 0.6),    # Sunny -> Rainy, Sunny
            nrow = 2, byrow = TRUE)
rownames(P) <- colnames(P) <- c("Rainy", "Sunny")

# Function to simulate chain
simulate_chain <- function(P, initial_state, n_steps) {
  states <- numeric(n_steps)
  k <- nrow(P)
  
  states[1] <- initial_state
  for (t in 2:n_steps) {
    states[t] <- sample(1:k, size = 1, prob = P[states[t-1], ])
  }
  return(states)
}

# Run simulation
n <- 1000
chain <- simulate_chain(P, initial_state = 1, n_steps = n)

# Convert to labels
labels <- c("Rainy", "Sunny")
chain_labels <- labels[chain]

# Plot
head(chain_labels, 20)
plot(chain, type = "l", xlab = "Time", ylab = "State",
     main = "Markov Chain Simulation", ylim = c(0.5, 2.5))
abline(h = 1, lty = 2, col = "gray")
abline(h = 2, lty = 2, col = "gray")

# Empirical stationary distribution
empirical_pi <- table(chain) / n
cat("Empirical stationary:", empirical_pi, "
")

# True stationary distribution
# System: (t(P) - I) %*% pi = 0 and sum(pi) = 1
# Discards the first equation from pi = pi P and inserts sum(pi) = 1
A <- t(P) - diag(2)
A[1, ] <- rep(1, 2)     # replaces the 1st equation by the sum condition
b <- c(1, 0)            # 1st row: pi_Rainy + pi_Sunny = 1; 2nd row: remaining equation = 0

pi_true <- solve(A, b)
names(pi_true) <- c("Rainy", "Sunny")
cat("True stationary:", pi_true, "
")

# Exercise 2: Convergence to Stationarity

# Run multiple chains from different starting points
n_chains <- 10
n_steps <- 200

chain_starts <- sample(1:2, n_chains, replace = TRUE)

# Store proportions of state 1 over time
prop_over_time <- matrix(0, nrow = n_steps, ncol = n_chains)

for (c in 1:n_chains) {
  chain <- simulate_chain(P, initial_state = chain_starts[c],
                          n_steps = n_steps)
  prop_over_time[, c] <- cumsum(chain == 1) / 1:n_steps
}

# Plot convergence
matplot(prop_over_time, type = "l", lty = 1,
        xlab = "Time", ylab = "Proportion of Rainy Days",
        main = "Convergence to Stationarity")
abline(h = pi_true[1], col = "red", lwd = 2)
legend("topright", legend = "Stationary", col = "red", lwd = 2)

# Convergence of transition probabilities
compute_n_step_probs <- function(P, n_steps) {
  P_n <- P
  probs <- array(0, dim = c(2, 2, n_steps))
  probs[, , 1] <- P
  
  for (t in 2:n_steps) {
    P_n <- P_n %*% P
    probs[, , t] <- P_n
  }
  return(probs)
}

# Compute n-step probabilities
n_steps <- 50
probs <- compute_n_step_probs(P, n_steps)

# Plot convergence of P^n to stationary
par(mfrow = c(2, 2), mar = c(3.5, 3.5, 2, 1))
for (i in 1:2) {
  for (j in 1:2) {
    plot(1:n_steps, probs[i, j, ], type = "l",
         xlab = "n", ylab = paste("P^n", i, j),
         main = paste("P^n[", i, ",", j, "]"))
    abline(h = pi_true[j], col = "red", lty = 2)
  }
}
par(mfrow = c(1, 1))



# Exercise 3: 3-State Markov Chain

# 3-state transition matrix
P3 <- matrix(c(0.5, 0.3, 0.2,
               0.2, 0.6, 0.2,
               0.3, 0.3, 0.4), nrow = 3, byrow = TRUE)

# Simulate
n <- 1000
chain3 <- simulate_chain(P3, initial_state = 1, n_steps = n)

# Compute stationary distribution
# Solves: (t(P3) - I) %*% pi = 0 and sum(pi) = 1
# Replaces the 1st equation of pi = pi P by sum(pi) = 1

A3 <- t(P3) - diag(3)
A3[1, ] <- rep(1, 3)    # 1st row: pi1 + pi2 + pi3 = 1
b3 <- c(1, 0, 0)        # 1st row = 1; additional equations = 0

pi3 <- solve(A3, b3)
names(pi3) <- c("S1", "S2", "S3")
cat("Stationary distribution:", pi3, "
")

# Empirical distribution
empirical_pi3 <- table(chain3) / n
cat("Empirical:", empirical_pi3, "
")

# Plot
plot(chain3, type = "l", xlab = "Time", ylab = "State",
     main = "3-State Markov Chain", ylim = c(0.5, 3.5))

# Exercise 4: Detailed Balance

# Construct a chain from a stationary distribution
# using detailed balance
pi_target <- c(0.3, 0.4, 0.3)

# Construct symmetric proposal matrix
Q <- matrix(c(0, 0.5, 0.5,
              0.5, 0, 0.5,
              0.5, 0.5, 0), nrow = 3, byrow = TRUE)

# Construct P using Metropolis rule
P_constructed <- Q
for (i in 1:3) {
  for (j in 1:3) {
    if (i != j) {
      alpha <- min(1, (pi_target[j] * Q[j, i]) /
                      (pi_target[i] * Q[i, j]))
      P_constructed[i, j] <- Q[i, j] * alpha
    }
  }
}

# Fill diagonal
for (i in 1:3) {
  P_constructed[i, i] <- 1 - sum(P_constructed[i, -i])
}

# Verify detailed balance
for (i in 1:3) {
  for (j in 1:3) {
    lhs <- pi_target[i] * P_constructed[i, j]
    rhs <- pi_target[j] * P_constructed[j, i]
    if (abs(lhs - rhs) > 1e-10) {
      cat("Detailed balance violated for", i, j, "
")
    }
  }
}
cat("Detailed balance satisfied!
")

# Simulate and verify
chain_constructed <- simulate_chain(P_constructed, initial_state = 1,
                                    n_steps = 10000)
emp_pi <- table(chain_constructed) / 10000
cat("Target pi:", pi_target, "
")
cat("Empirical pi:", emp_pi, "
")

# 5. Discussion Questions:
# - How does the transition matrix determine the behavior of a Markov chain?
# The transition matrix $P$ specifies all one-step transition probabilities, 
# which govern irreducibility, periodicity, the rate of convergence to 
# equilibrium (controlled by its second largest eigenvalue), and the 
# stationary distribution.

# - Why is the stationary distribution important for MCMC?
# MCMC designs a Markov chain whose stationary distribution matches the
# target distribution pi, ensuring that after a burn-in period, simulated 
# states represent samples from pi.

# - What is the relationship between detailed balance and stationarity?
# Detailed balance (pi_i P_ij = pi_j P_ji for all i, j) is a sufficient—though 
# not necessary—condition guaranteeing that pi is a stationary distribution of the chain.

# 6. Challenge Problems:
# 6.1. Create a 4-state Markov chain and compute its stationary distribution.
set.seed(123)
P4 <- matrix(c(0.4, 0.3, 0.2, 0.1,
               0.2, 0.4, 0.3, 0.1,
               0.1, 0.2, 0.4, 0.3,
               0.2, 0.1, 0.2, 0.5), nrow = 4, byrow = TRUE)

A4 <- t(P4) - diag(4)
A4[1, ] <- 1
pi4 <- solve(A4, c(1, 0, 0, 0))
names(pi4) <- paste0("S", 1:4)
cat("Exact stationary distribution (4-state):", pi4, "\n")

# 6.2. Simulate a Markov chain and use it to estimate the stationary distribution of a known chain.
set.seed(123)
steps_list <- c(500, 2000, 10000, 50000)

est_table <- t(sapply(steps_list, function(ns) {
  ch <- simulate_chain(P4, initial_state = 1, n_steps = ns)
  as.numeric(table(factor(ch, levels = 1:4)) / ns)
}))
colnames(est_table) <- paste0("S", 1:4)
rownames(est_table) <- paste0("n=", steps_list)

rbind(est_table, Exact = pi4)

# 6.3. Implement the Metropolis algorithm to construct a chain with a given stationary distribution.
set.seed(123)

build_metropolis_chain <- function(pi_target, Q) {
  k <- length(pi_target)
  P_mat <- matrix(0, nrow = k, ncol = k)
  for (i in 1:k) {
    for (j in 1:k) {
      if (i != j && Q[i, j] > 0) {
        alpha <- min(1, (pi_target[j] * Q[j, i]) / (pi_target[i] * Q[i, j]))
        P_mat[i, j] <- Q[i, j] * alpha
      }
    }
    P_mat[i, i] <- 1 - sum(P_mat[i, -i])
  }
  P_mat
}

pi_goal <- c(0.1, 0.2, 0.3, 0.4)
Q4 <- matrix(1/3, nrow = 4, ncol = 4)
diag(Q4) <- 0

P_met <- build_metropolis_chain(pi_goal, Q4)
ch_met <- simulate_chain(P_met, initial_state = 1, n_steps = 20000)
emp_met <- as.numeric(table(factor(ch_met, levels = 1:4)) / 20000)

cat("Target pi:   ", pi_goal, "\n")
cat("Empirical pi:", emp_met, "\n")