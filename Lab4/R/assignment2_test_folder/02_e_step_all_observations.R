# E-step for all observations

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


