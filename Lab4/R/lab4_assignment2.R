# Lab 4 (Block 2), Assignment 2: Mixture models
#
# EM algorithm for a Bernoulli mixture model, fitted with M = 2, 3 and 4
# clusters. Built on the template in LabBlock2_2026.pdf. The EM loop is wrapped
# in a function so it can be run once per M, and so the template's names
# (pi, mu, w, ...) stay local instead of clashing with Assignment 3, which
# uses the same names.

set.seed(1234567890)

# Settings ----------------------------------------------------------------------

a2_max_it <- 100      # max number of EM iterations
a2_min_change <- 0.1  # min change in log lik between two consecutive iterations
a2_n <- 1000          # number of training points
a2_D <- 10            # number of dimensions

# True model --------------------------------------------------------------------

a2_true_pi <- c(1/3, 1/3, 1/3)  # true mixing coefficients
a2_true_mu <- matrix(nrow = 3, ncol = a2_D)  # true conditional distributions
a2_true_mu[1, ] <- c(0.5, 0.6, 0.4, 0.7, 0.3, 0.8, 0.2, 0.9, 0.1, 1)
a2_true_mu[2, ] <- c(0.5, 0.4, 0.6, 0.3, 0.7, 0.2, 0.8, 0.1, 0.9, 0)
a2_true_mu[3, ] <- c(0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5)

# Producing the training data ---------------------------------------------------

a2_x <- matrix(nrow = a2_n, ncol = a2_D) # training data
for (i in 1:a2_n) {
  m <- sample(1:3, 1, prob = a2_true_pi)
  for (d in 1:a2_D) {
    a2_x[i, d] <- rbinom(1, 1, a2_true_mu[m, d])
  }
}
rm(i, m, d)

# Plot helpers ------------------------------------------------------------------
# Plots each row of an (M x D) matrix of Bernoulli parameters as one line, for
# any number of clusters. Used for the true mu and for the fitted ones.

a2_plot_mu <- function(mu, main = "") {
  cols <- c("blue", "red", "green", "orange")
  plot(mu[1, ], type = "o", col = cols[1], ylim = c(0, 1),
       xlab = "Dimension d", ylab = "mu", main = main)
  for (m in seq_len(nrow(mu))[-1]) {
    points(mu[m, ], type = "o", col = cols[m])
  }
}

# EM algorithm ------------------------------------------------------------------
# x: (n x D) binary data matrix. M: number of clusters.
# verbose = TRUE plots mu and prints the log likelihood at every iteration,
# like the template does. Keep it FALSE when the report is rendered.
# Returns the final parameters, the log likelihood per iteration and the
# number of iterations run.

a2_em_bernoulli <- function(x, M,
                            max_it = a2_max_it,
                            min_change = a2_min_change,
                            verbose = FALSE) {
  n <- nrow(x)
  D <- ncol(x)

  # Objects we need to estimate
  w <- matrix(nrow = n, ncol = M)   # weights
  pi <- vector(length = M)          # mixing coefficients
  mu <- matrix(nrow = M, ncol = D)  # conditional distributions
  llik <- vector(length = max_it)   # log likelihood of the EM iterations

  # Random initialization of the parameters (pi and µ)
  pi <- runif(M, 0.49, 0.51) # generate M numbers close to 50%
  pi <- pi / sum(pi)         # normalize to sum to 1

  # Generate M number of µ-vectors
  for (m in 1:M) {
    mu[m, ] <- runif(D, 0.49, 0.51)
  }

  for (it in 1:max_it) {
    if (verbose) {
      a2_plot_mu(mu, main = paste("M =", M, ", iteration", it))
      Sys.sleep(0.5)
    }

    # E-step: Computation of the weights

    p_x_given_y <- numeric(M)
    p_x <- numeric(n)

    for (i in 1:n) {
      x_i <- x[i, ]

      # Calculate the class-conditional probabilities for observation i
      for (m in 1:M) {
        p_x_given_y[m] <- prod(
          dbinom(x_i, size = 1, prob = mu[m, ])
        )
      }

      # Calculate the joint probabilities
      p_joint <- p_x_given_y * pi

      # Calculate the marginal probability
      p_x[i] <- sum(p_joint)

      # Calculate the responsibilities and store in w
      w[i, ] <- p_joint / p_x[i]

    }


    # Log likelihood computation
    llik[it] <- sum(log(p_x))

    if (verbose) {
      cat("iteration: ", it, "log likelihood: ", llik[it], "\n")
      flush.console()
    }

    # Stop if the log likelihood has not changed significantly
    if (it > 1 && abs(llik[it] - llik[it - 1]) < min_change) {
      break
    }

    # M-step: ML parameter estimation from the data and weights

    ## Update mixing coefficients (pi)
    pi <- colSums(w) / n

    ## Update conditional distributions (mu)
    for (m in 1:M) {
      mu[m, ] <- colSums(w[, m] * x) / sum(w[, m])
    }
  }

  list(pi = pi, mu = mu, llik = llik[1:it], iterations = it)
}

# Fits for M = 2, 3, 4 ----------------------------------------------------------

a2_Ms <- c(2, 3, 4)
a2_fits <- lapply(a2_Ms, function(M) a2_em_bernoulli(a2_x, M))

names(a2_fits) <- paste0("M", a2_Ms)

# Results for the report --------------------------------------------------------

# Summary df
a2_summary <- data.frame(
  M = a2_Ms,
  iterations = sapply(a2_fits, function(f) f$iterations),
  final_llik = sapply(a2_fits, function(f) tail(f$llik, 1)),
  mixing     = vapply(a2_fits, function(f) {
    paste(sprintf("%.3f", f$pi), collapse = ", ")
  }, character(1))
)

# plot of true mu
a2_plot_true_mu <- function() {
  a2_plot_mu(a2_true_mu, main = "True mu")
}

# Plot log likelihood over iterations
a2_plot_llik_it <- function(M) {
  fit <- a2_fits[[paste0("M", M)]]
  plot(fit$llik, type = "o", xlab = "Iteration", ylab = "Log-likelihood",
       main = paste("M =", M))
  par(mfrow = c(1, 1))
}


# plot of fitted mu next to the log likelihood trace for one M.
a2_plot_fit <- function(M) {
  fit <- a2_fits[[paste0("M", M)]]
  par(mfrow = c(1, 2))
  # Estimated mu vectors
  a2_plot_mu(fit$mu, main = paste("Fitted mu, M =", M))
  # Log lik over iterations
  a2_plot_llik_it(M)
}

# Further analysis of middle components in M4-model
a2_middle <- order(a2_fits$M4$mu[, 10])[2:3]
a2_middle_pi <- a2_fits$M4$pi[a2_middle]
a2_middle_mu <- a2_fits$M4$mu[a2_middle, , drop = FALSE]
a2_combined_mu <- colSums(a2_middle_pi * a2_middle_mu) / sum(a2_middle_pi)
a2_llik_gain <- diff(a2_summary$final_llik)
