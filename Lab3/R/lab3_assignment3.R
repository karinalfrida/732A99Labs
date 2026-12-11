########################################################################
##### using supplied code from Lisam:
# Lab 3 block 1 of 732A99/TDDE01/732A68 Machine Learning
# Author: jose.m.pena@liu.se
# Made for teaching purposes

# attaching the kernlab library & setting seed
library(kernlab)
set.seed(1234567890) # importantly before the sample() call, not moved

# attaching the spam data set
data(spam)

# sampling random row numbers
foo <- sample(nrow(spam))

# using the random row numbers to shuffle rows
spam <- spam[foo,]

# splitting the data into training (n=3000), 
# validation (n=800) and test (n=800) subsets
tr <- spam[1:3000, ]
va <- spam[3001:3800, ]
trva <- spam[1:3800, ]
te <- spam[3801:4601, ] 

# training 16 candidate SVMs (for hyperparameter C selection)
by <- 0.3 # step size
err_va <- NULL
for(i in seq(by,5,by)){
  # note that type ~. is the formula!
  filter <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=i,scaled=FALSE)
  # predict (excluding the response column #58)
  mailtype <- predict(filter,va[,-58])
  # construct a confusion matrix
  t <- table(mailtype,va[,58])
  # calculate misclassification rate
  err_va <-c(err_va,(t[1,2]+t[2,1])/sum(t))
}

##### code added #####
# tabulating C and misclassification Error (MCE) values
C_MCE_values_table <- 
  tibble(C = seq(by, 5, by), Validation_MCE = err_va)

# extracting min MCE with its C
C_MCE_min <- 
  C_MCE_values_table |> 
  slice_min(order_by=Validation_MCE)
##### end code added #####


# optimal C
C_opt <- C_MCE_min$C

##### code added ------------------------------------------------------------------------------------#####
# plot of validation for the respective C values
plot(
  C_MCE_values_table$C, C_MCE_values_table$Validation_MCE,
  type = "b",
  xlab = "C",
  ylab = "Validation error",
  main = "SVM hyperparameter selection"
)
abline(v = C_opt, col = "red", lty = 2)
##### end code added --------------------------------------------------------------------------------#####

# (below which.min(err_va) gives the index for the smallest validation misclassification rate)
# training 4 SVM filters, all using the optimal C

# training using the training subset, evaluation using the validation subset
# NOT a n independent evaluation
filter0 <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter0,va[,-58])
t <- table(mailtype,va[,58])
err0 <- (t[1,2]+t[2,1])/sum(t)
err0

# training using the training subset, evaluation using the test subset
filter1 <- ksvm(type~.,data=tr,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter1,te[,-58])
t <- table(mailtype,te[,58])
err1 <- (t[1,2]+t[2,1])/sum(t)
err1

# training using the combined training+validation subsets, evaluation using the test subset
filter2 <- ksvm(type~.,data=trva,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter2,te[,-58])
t <- table(mailtype,te[,58])
err2 <- (t[1,2]+t[2,1])/sum(t)
err2

# training using the entire data set, evaluation using the test subset
# NOT a n independent evaluation
filter3 <- ksvm(type~.,data=spam,kernel="rbfdot",kpar=list(sigma=0.05),C=which.min(err_va)*by,scaled=FALSE)
mailtype <- predict(filter3,te[,-58])
t <- table(mailtype,te[,58])
err3 <- (t[1,2]+t[2,1])/sum(t)
err3

##### code added ------------------------------------------------------------------------------------#####
which.min(err_va) * by
c(err0 = err0, err1 = err1, err2 = err2, err3 = err3)

##### end code added --------------------------------------------------------------------------------#####

 Questions

# 1. Which filter do we return to the user ? filter0, filter1, filter2 or filter3? Why?
filter3

# 2. What is the estimate of the generalization error of the filter returned to the user? err0, err1, err2 or err3? Why?
err2

# 3. Implementation of SVM predictions.

# indices of support vectors
sv<-alphaindex(filter3)[[1]]

# signed coefficients for the support vectors
co<-coef(filter3)[[1]]

# intercept for the decision function
inte<- - b(filter3)

k<-NULL
for(i in 1:10){ # We produce predictions for just the first 10 points in the dataset.
  k2<-NULL
  for(j in 1:length(sv)){
    k2<- c(k2, co[j] * exp(-0.05 * sum((spam[i, -58] - spam[sv[j], -58])^2))) # added
  }
  k<- c(k, sum(k2) + inte) # added
}

predict(filter3,spam[1:10,-58], type = "decision")
