# E-step for one observation, step by step
#
# Study script for Lab 4, Assignment 2 (Bernoulli mixture model, EM).
# Builds the E-step weights w_i = P(Y = m | x_i) for a single observation,
# one probability at a time. Uses the true parameters, so there is no EM
# iteration yet. 02_e_step_all_observations.R does the same for every
# observation.
#
# Run lab4_assignment2.R first: Part 2 uses a2_x, a2_true_pi and a2_true_mu.


# Part 1: Bernoulli probabilities with dbinom() ---------------------------------
# dbinom() with size = 1 is the Bernoulli pmf: mu^x * (1 - mu)^(1 - x).

dbinom(x = 1, size = 1, prob = 0.9)  # 0.9, P(x = 1) = mu
dbinom(x = 0, size = 1, prob = 0.9)  # 0.1, P(x = 0) = 1 - mu

# A toy observation with 3 dimensions, and one cluster's probability profile
x_i <- c(1, 0, 1)
mu_1 <- c(0.9, 0.1, 1.0)

# dbinom() is vectorised: one probability per dimension
dbinom(x_i, size = 1, prob = mu_1)        # 0.9 0.9 1.0

# Given the cluster, the dimensions are independent, so the probability of the
# whole vector is the product. This is Bern(x_i | mu_1).
prod(dbinom(x_i, size = 1, prob = mu_1))  # 0.81


# Part 2: E-step for the first training observation -----------------------------

# First observation in the training data
x_i <- a2_x[1, ]

# True probability profile for each cluster
mu_1 <- a2_true_mu[1, ]
mu_2 <- a2_true_mu[2, ]
mu_3 <- a2_true_mu[3, ]

# Class-conditional probabilities: P(x_i | Y = m)
# Probability of observing these answers, given the cluster
p_x_given_y <- c(
  prod(dbinom(x_i, size = 1, prob = mu_1)),
  prod(dbinom(x_i, size = 1, prob = mu_2)),
  prod(dbinom(x_i, size = 1, prob = mu_3))
)
p_x_given_y

# Joint probabilities: P(x_i, Y = m)
# Probability of belonging to cluster m AND observing these answers
p_joint <- p_x_given_y * a2_true_pi

# Marginal probability: P(x_i)
# Probability of observing these answers, whatever the cluster
p_x <- sum(p_joint)  # sum over the clusters m

# Posterior probabilities: P(Y = m | x_i), the E-step weights for observation i
# Probability of belonging to each cluster, GIVEN these answers
w_i <- p_joint / p_x
w_i
sum(w_i)  # 1: the observation belongs to exactly one of the clusters
