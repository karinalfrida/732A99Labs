
library(tidyverse)
library(mvtnorm)
set.seed(123)
a3_N=300 # number of training points
a3_M=3000 # number of test points
a3_D=2 # number of dimensions (number of input variables)

# training data (rows for observations, columns for x1 x2 and y)
a3_tr <- matrix(nrow=a3_N, ncol=a3_D+1) # training data
# test data (rows for observations, columns for x1 x2 and y):
a3_te <- matrix(nrow=a3_M, ncol=a3_D+1) 

a3_B <- 10 # number of bootstrap samples

# class predictions for the test data from
# the individual predictors
# producing the training data:
a3_pte <- matrix(nrow=a3_M,ncol=a3_B) 

a3_mu1<-c(0,0)
a3_Sigma1 <- matrix(c(5,1,1,5),a3_D,a3_D)
# observations from Gaussian component 1:
a3_dat1<-rmvnorm(n = 1100, a3_mu1, a3_Sigma1) 

a3_mu2<-c(4,6)
a3_Sigma2 <- matrix(c(5,-1,-1,5),a3_D,a3_D)
# observations from Gaussian component 2:
a3_dat2<-rmvnorm(n = 1100, a3_mu2, a3_Sigma2)

a3_mu3<-c(7,2)
a3_Sigma3 <- matrix(c(3,2,2,3),a3_D,a3_D)
# observations from Gaussian component 3:
a3_dat3<-rmvnorm(n = 1100, a3_mu3, a3_Sigma3)

plot(a3_dat1,xlim=c(-10,15),ylim=c(-10,15))
points(a3_dat2,col="red")
points(a3_dat3,col="blue")

# Plot (and save the plot as PNG)
png("figures/a3_fig1.png",
    width = 6, height = 6, units = "in", res = 300,
    bg = "white")

plot(a3_dat1[,1], a3_dat1[,2],
     xlim = c(-10, 15),
     ylim = c(-10, 15),
     xlab = "",
     ylab = "",
     col = adjustcolor("black", alpha.f = 0.54))

points(a3_dat2, col = adjustcolor("red", alpha.f = 0.4))
points(a3_dat3, col = adjustcolor("blue", alpha.f = 0.4))

title(xlab = "x1", ylab = "x2")

dev.off()

# construct (class) labeled training and test datasets 
# from the observations generated from the three Gaussian distributions
a3_tr[1:100,]<-c(a3_dat1[1:100,],rep(1,100))
a3_tr[101:200,]<-c(a3_dat2[1:100,],rep(2,100))
a3_tr[201:300,]<-c(a3_dat3[1:100,],rep(3,100))
a3_te[1:1000,]<-c(a3_dat1[101:1100,],rep(1,1000))
a3_te[1001:2000,]<-c(a3_dat2[101:1100,],rep(2,1000))
a3_te[2001:3000,]<-c(a3_dat3[101:1100,],rep(3,1000))

# setup for training of a generative model
a3_K=3 # number of classes
a3_pi <- vector(length=a3_K) # mixing coefficients
a3_mu <- matrix(nrow=a3_K, ncol=a3_D) # class conditional means
a3_Sigma <- array(dim=c(a3_D,a3_D,a3_K)) # class conditional covariances
a3_p <- matrix(nrow=a3_M, ncol=a3_K) # posterior class probabilities

a3_joint <- matrix(nrow = a3_M, ncol = a3_K) # joint probabilities


# naming classes and input variables for clarity

# class_1, class_2,class_3
a3_class_names <- paste0("class_", 1:a3_K) 
# x1, x2, y
a3_data_names <- c("x1", "x2", "y")
# x1, x2
a3_input_names <- a3_data_names[1:a3_D] 

# naming the columns for clarity
colnames(a3_tr) <- a3_data_names 
colnames(a3_te) <- a3_data_names 

# estimated model parameters
names(a3_pi) <- a3_class_names
colnames(a3_joint) <- a3_class_names

dimnames(a3_mu) <- 
  list(a3_class_names, a3_input_names)

dimnames(a3_Sigma) <- 
  list(a3_input_names, a3_input_names, a3_class_names)

# prediction matrices
colnames(a3_p) <- a3_class_names
colnames(a3_pte) <- paste0("model_", 1:a3_B)

# estimation of class prior probabilities 
# (= relative frequency of the class = mean of the indicator),
# the class conditional mean and the class conditional covariance):

# loop over classes
for (a3_k in 1:a3_K) { 

  # Extract input observations belonging to class k
  a3_x_k <- a3_tr[a3_tr[, 3] == a3_k, 1:a3_D]
  # eqivalent:
  # a3_x_k <- a3_tr[a3_tr[, "y"] == a3_k,c("x1", "x2")]

  # Number of observations belonging to class k
  a3_N_k <- nrow(a3_x_k)

  # Estimate mixing coefficient = class prior probability
  a3_pi[a3_k] <- a3_N_k / a3_N

  # Estimate class-conditional mean vector
  a3_mu[a3_k, ] <- colMeans(a3_x_k) # only input data (x1,x2)

    # Centre the class-specific input observations
  a3_Z_k <- scale(a3_x_k, center = a3_mu[a3_k, ], scale = FALSE)

  # Estimate class-conditional covariance matrix
  a3_Sigma[, , a3_k] <- crossprod(a3_Z_k) / a3_N_k

}


# extracting input variables (test input vectors)
a3_X_test <- a3_te[, c("x1", "x2")]

# calculate the joint densities (all classes for each observation)
for (a3_k in 1:a3_K) {
  a3_joint[, a3_k] <-
    a3_pi[a3_k] * 
    dmvnorm(a3_X_test, mean = a3_mu[a3_k, ],sigma = a3_Sigma[, , a3_k])
}

# calculate the marginal densities
a3_marginal <- rowSums(a3_joint)

# calculate the posterior class probabilities (using Bayes' theorem)
a3_p <- a3_joint / a3_marginal # equal length vectors!

# sanity checks
all(
  # correct dimensions
  (dim(a3_p) == c(3000,3)), 
  # all 0<= p <= 1
  (range(a3_p)[1]>=0) & (range(a3_p)[2]<=1), 
  # p for an observation sum to 1, for all observations
  # isTRUE() used since if not TRUE all.equal() returns a string
  isTRUE(all.equal(rowSums(a3_p), rep(1, a3_M))), 
  # no missing values
  !anyNA(a3_p),
  # all values finite
  all(is.finite(a3_p)))

# using the posterior class probabilities for predictions
# ties.method = "first" for a deterministic classification
a3_y_pred <- max.col(a3_p, ties.method = "first")

# misclassification rate
a3_MCE_test <- mean(a3_te[, "y"] != a3_y_pred)

# confusion matrix test
a3_confusion <- table( Actual = a3_te[, "y"], Predicted = a3_y_pred)

# class-specific MCE
a3_MCE_class <- 1 -
  diag(a3_confusion) / rowSums(a3_confusion)

a3_MCE_class_table <- 
  a3_MCE_class |> 
  as_tibble_row() |> 
  set_names(a3_class_names)

#################################################################################
##### combined classifier #####
#################################################################################

a3_classifier <- function(a3_train, a3_test, a3_K = 3) {

  # Dimensions
  a3_N <- nrow(a3_train)
  a3_M <- nrow(a3_test)
  a3_D <- ncol(a3_train) - 1

  # Names
  a3_class_names <- paste0("class_", 1:a3_K)
  a3_input_names <- colnames(a3_train)[1:a3_D]

  # Initialize model parameters
  a3_pi <- vector(length = a3_K)
  a3_mu <- matrix(nrow = a3_K, ncol = a3_D)
  a3_Sigma <- array(dim = c(a3_D, a3_D, a3_K))

  # Learning the generative model
  for (a3_k in 1:a3_K) {

    # Class-specific observations
    a3_x_k <- a3_train[
      a3_train[, "y"] == a3_k,
      a3_input_names,
      drop = FALSE
    ]
    a3_N_k <- nrow(a3_x_k)

    # Estimate class prior probability
    a3_pi[a3_k] <- a3_N_k / a3_N

    # Estimate class-conditional mean vector
    a3_mu[a3_k, ] <- colMeans(a3_x_k)

    # Centre the observations
    a3_Z_k <- scale(a3_x_k, center = a3_mu[a3_k, ], scale = FALSE)

    # Estimate class-conditional covariance matrix
    a3_Sigma[, , a3_k] <- crossprod(a3_Z_k) / a3_N_k
  }

  # Name the estimated parameters
  names(a3_pi) <- a3_class_names

  dimnames(a3_mu) <-
    list(a3_class_names, a3_input_names)

  dimnames(a3_Sigma) <-
    list(a3_input_names, a3_input_names, a3_class_names)

  # Deriving the discriminative model
  a3_X_test <- a3_test[, a3_input_names, drop = FALSE]

  a3_joint <- matrix(nrow = a3_M, ncol = a3_K)
  colnames(a3_joint) <- a3_class_names

  for (a3_k in 1:a3_K) {

    a3_joint[, a3_k] <-
      a3_pi[a3_k] *
      dmvnorm(
        a3_X_test,
        mean = a3_mu[a3_k, ],
        sigma = a3_Sigma[, , a3_k]
      )
  }

  # Marginal densities
  a3_marginal <- rowSums(a3_joint)

  # Posterior class probabilities
  a3_p <- a3_joint / a3_marginal

  # Predict class labels
  a3_y_pred <- max.col(a3_p, ties.method = "first")

  return(a3_y_pred)
}

#################################################################################
##### bagging #####
#################################################################################

##### bootstrap #####
set.seed(12345) # once!
a3_boot_indices <- 
  sample(1:a3_N, # all available indices in the training dataset
  size = a3_N * a3_B, # all indices * number of bootstrap datasets
  replace = TRUE # WITH replacement
) |> 
 matrix(nrow = a3_N, ncol = a3_B)

colnames(a3_boot_indices) <- paste0("bootstrap_", 1:a3_B)

# create a tibble with B rows, one for each bootstrap set, 
# a named list of indices and a named list of x1, x2, y triplets
a3_boot_data <-
  tibble(
    a3_bootstrap = colnames(a3_boot_indices),
    a3_indices = asplit(a3_boot_indices, MARGIN = 2)
  ) |>
  mutate(
    # construct bootstrap training datasets
    a3_train = map(
      a3_indices,
      \(a3_idx) a3_tr[a3_idx, , drop = FALSE]),

    # add number of unique observations
    a3_n_unique = map_int(
      a3_indices,
      \(a3_idx) length(unique(a3_idx))
    ),

    # add proportion of unique observations
    a3_prop_unique = a3_n_unique / a3_N,

    # add absolute class frequencies
    a3_class_counts = map(
      a3_train,
      \(a3_dat) table(
        factor(a3_dat[, "y"], levels = 1:a3_K))),

    # add relative class frequencies
    a3_class_props = map(
      a3_class_counts,
      prop.table),

    # learn classifiers and predict class labels
    a3_predictions = map(
      a3_train,
      a3_classifier,
      a3_test = a3_te,
      a3_K = a3_K),

    # test MCEs
    a3_MCE = map_dbl(
      a3_predictions,
      \(a3_pred) mean(a3_pred != a3_te[, "y"]))) |>
  # make the proportions explicit in own columns
  unnest_wider(
    a3_class_props,
    names_sep = "_")

a3_boot_summary <-
  a3_boot_data |>
  select(
    a3_bootstrap,
    a3_n_unique,
    a3_prop_unique,
    starts_with("a3_class_props_"),
    a3_MCE
  ) |> 
  magrittr::set_colnames(c("Bootstrap", "Unique (n)", "Unique (prop)",
    "Class 1 (prop)", "Class 2 (prop)" ,"Class 3 (prop)", "MCE"))


# collecting prediction columns
a3_pte <- do.call(cbind, a3_boot_data$a3_predictions)

colnames(a3_pte) <- paste0("model_", 1:a3_B)


# helper function that returns the mode/majority of a vector 
# (generic code provided)

a3_getmode <- function(a3_v) {
a3_uniqv <- unique(a3_v)
a3_uniqv[which.max(tabulate(match(a3_v, a3_uniqv)))]
}

a3_y_pred_bag <-
  a3_pte |>
  asplit(MARGIN = 1) |>
  map_int(a3_getmode)

a3_MCE_bag <- 
  mean(a3_y_pred_bag != a3_te[, "y"])

# comparison table
a3_MCE_comparison <-
  tibble(
    Model = c(
      "Original classifier",
      "Mean individual bootstrap classifier",
      "Bagged classifier"
    ),
    MCE = c(a3_MCE_test, mean(a3_boot_data$a3_MCE), a3_MCE_bag))