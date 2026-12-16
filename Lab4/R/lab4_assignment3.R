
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

# plot (and save the plot as pdf)
pdf("a3_fig1.pdf", width = 6, height = 6)
plot(a3_dat1, xlim = c(-10, 15), ylim = c(-10, 15))
points(a3_dat2, col = "red")
points(a3_dat3, col = "blue")
dev.off()

# construct (class) labeled training and test datasets 
# from the observations generated from the three Gaussian distributions
a3_tr[1:100,]<-c(a3_dat1[1:100,],rep(1,100))
a3_tr[101:200,]<-c(a3_dat2[1:100,],rep(2,100))
a3_tr[201:300,]<-c(a3_dat3[1:100,],rep(3,100))
a3_te[1:1000,]<-c(a3_dat1[101:1100,],rep(1,1000))
a3_te[1001:2000,]<-c(a3_dat2[101:1100,],rep(2,1000))
a3_te[2001:3000,]<-c(a3_dat3[101:1100,],rep(3,1000))

# naming the columns for clarity
colnames(a3_tr) <- c("x1", "x2", "y")
colnames(a3_te) <- c("x1", "x2", "y")


# setup for training of a generative model
a3_K=3 # number of classes
a3_pi <- vector(length=a3_K) # mixing coefficients
a3_mu <- matrix(nrow=a3_K, ncol=a3_D) # class conditional means
a3_Sigma <- array(dim=c(a3_D,a3_D,a3_K)) # class conditional covariances
a3_p <- matrix(nrow=a3_M, ncol=a3_K) # posterior class probabilities

# naming for clarity
# classes and input variables
a3_class_names <- paste0("class_", 1:a3_K)
a3_input_names <- colnames(a3_tr)[1:a3_D]

# estimated model parameters
names(a3_pi) <- a3_class_names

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




# returns the mode/majority of a vector

# a3_getmode <- function(a3_v) {
#   a3_uniqv <- unique(a3_v)
#   a3_uniqv[which.max(tabulate(match(a3_v, a3_uniqv)))]
# }