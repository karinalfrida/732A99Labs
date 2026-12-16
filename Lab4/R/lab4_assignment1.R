# Assignment 1: Ensemble methods
library(randomForest)

# Labeling rules for the three classification problems ------------------------
rule_diagonal <- function(x1, x2) as.numeric(x1 < x2)
rule_half     <- function(x1, x2) as.numeric(x1 < 0.5)
rule_checker  <- function(x1, x2) as.numeric((x1 < 0.5 & x2 < 0.5) |
                                               (x1 > 0.5 & x2 > 0.5))

# Test data (1000 points), produced with the code from the lab instructions ----
make_test_data <- function(rule) {
  set.seed(1234)
  x1 <- runif(1000)
  x2 <- runif(1000)
  list(data = cbind(x1, x2), labels = as.factor(rule(x1, x2)))
}

# One experiment ---------------------------------------------------------------
# For each of n_datasets training sets of size 100: learn random forests with
# 1, 10 and 100 trees and compute their misclassification error on the 
# test data.
run_experiment <- function(rule, nodesize, n_datasets = 1000,
                           n_trees = c(1, 10, 100)) {
  test <- make_test_data(rule)
  errors <- matrix(nrow = n_datasets, ncol = length(n_trees),
                   dimnames = list(NULL, paste(n_trees, "trees")))

  set.seed(12345)
  for (i in 1:n_datasets) {
    x1 <- runif(100)
    x2 <- runif(100)
    trdata <- cbind(x1, x2)
    trlabels <- as.factor(rule(x1, x2))

    for (j in seq_along(n_trees)) {
      rf <- randomForest(trdata, trlabels, ntree = n_trees[j],
                         nodesize = nodesize, keep.forest = TRUE)
      pred <- predict(rf, test$data)
      errors[i, j] <- mean(pred != test$labels)
    }
  }
  errors
}

# Run the three experiments ----------------------------------------------------
errors_diagonal <- run_experiment(rule_diagonal, nodesize = 25)
errors_half     <- run_experiment(rule_half,     nodesize = 25)
errors_checker  <- run_experiment(rule_checker,  nodesize = 12)

# Mean and variance of the misclassification errors ----------------------------
summarise_errors <- function(errors, name) {
  data.frame(Dataset  = name,
             Trees    = c(1, 10, 100),
             Mean     = colMeans(errors),
             Variance = apply(errors, 2, var),
             row.names = NULL)
}

results <- rbind(
  summarise_errors(errors_diagonal, "x1 < x2"),
  summarise_errors(errors_half,     "x1 < 0.5"),
  summarise_errors(errors_checker,  "Checkerboard")
)
results

# Plot of the three test datasets ----------------------------------------------
plot_test_data <- function() {
  par(mfrow = c(1, 3))
  for (d in list(list(rule_diagonal, "x1 < x2"),
                 list(rule_half, "x1 < 0.5"),
                 list(rule_checker, "Checkerboard"))) {
    test <- make_test_data(d[[1]])
    plot(test$data[, 1], test$data[, 2], col = as.numeric(test$labels),
         pch = 20, cex = 0.6, xlab = "x1", ylab = "x2", main = d[[2]], asp = 1)
  }
  par(mfrow = c(1, 1))
}
plot_test_data()
