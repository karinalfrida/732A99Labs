# E-step for all observations
#
# Study script for Lab 4, Assignment 2 (Bernoulli mixture model, EM).
# The E-step taken out of the EM loop and run on its own: the calculation from
# 01_e_step_one_observation.R, repeated for every observation to fill the
# weight matrix w (n x M).
#
# Run lab4_assignment2.R first: uses a2_x, a2_true_pi and a2_true_mu.


# Initialization ----------------------------------------------------------------
# TRUE:  start from the true parameters.
# FALSE: random parameters close to 0.5, as in the EM template.

use_true_params <- TRUE

M <- 3
x <- a2_x
n <- nrow(x)
D <- ncol(x)

w <- matrix(nrow = n, ncol = M)  # weights

if (use_true_params) {
  pi <- a2_true_pi
  mu <- a2_true_mu
} else {
  pi <- runif(M, 0.49, 0.51)
  pi <- pi / sum(pi)

  mu <- matrix(nrow = M, ncol = D)
  for (m in 1:M) {
    mu[m, ] <- runif(D, 0.49, 0.51)
  }
}


# E-step: computation of the weights --------------------------------------------

p_x_given_y <- numeric(M)

for (i in 1:n) {
  x_i <- x[i, ]

  # Class-conditional probabilities P(x_i | Y = m) for observation i
  for (m in 1:M) {
    p_x_given_y[m] <- prod(
      dbinom(x_i, size = 1, prob = mu[m, ])
    )
  }

  # Joint probabilities P(x_i, Y = m)
  p_joint <- p_x_given_y * pi

  # Marginal probability P(x_i)
  p_x <- sum(p_joint)

  # Posterior probabilities P(Y = m | x_i), stored as row i of w
  w[i, ] <- p_joint / p_x
}


# Checks ------------------------------------------------------------------------

dim(w)           # n x M: one row per observation, one column per cluster
head(w)
head(rowSums(w)) # every row should sum to 1

# What to look for:
# - True parameters: every row has a 0 for cluster 1 or cluster 2. In
#   dimension 10, mu is 1 in cluster 1 and 0 in cluster 2, so an observation
#   with x_10 = 0 can't come from cluster 1 and one with x_10 = 1 can't come
#   from cluster 2.
# - Random start: every weight is close to 1/3. All the mu are close to 0.5,
#   so the clusters look almost the same and the data can't tell them apart
#   yet. The small random differences are what EM builds on.
