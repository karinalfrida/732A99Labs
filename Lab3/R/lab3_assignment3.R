########################################################################
##### using supplied code from Lisam:
# Lab 3 block 1 of 732A99/TDDE01/732A68 Machine Learning
# Author: jose.m.pena@liu.se
# Made for teaching purposes

# attaching the kernlab library & setting seed
# (handled in main in final version)
# library(kernlab)
set.seed(1234567890) # importantly before the sample() call, not moved

# attaching the spam data set
data(spam)
a3_spam <- spam
rm(spam) # consistent naming of a3 variables

# sampling random row numbers (
a3_foo <- sample(nrow(a3_spam))

# using the random row numbers to shuffle rows
a3_spam <- a3_spam[a3_foo,]

# splitting the data into training (n=3000), 
# validation (n=800) and test (n=800) subsets
a3_tr <- a3_spam[1:3000, ]
a3_va <- a3_spam[3001:3800, ]
a3_trva <- a3_spam[1:3800, ]
a3_te <- a3_spam[3801:4601, ] 

# training 16 candidate SVMs (for hyperparameter C selection)
a3_by <- 0.3 # step size
a3_err_va <- NULL
for(a3_i in seq(a3_by,5,a3_by)){
  # note that type ~. is the formula!
  a3_filter <- 
    ksvm(
      type~.,
      data=a3_tr,
      kernel="rbfdot",
      kpar=list(sigma=0.05),
      C=a3_i,
      scaled=FALSE)
  # predict (excluding the response column #58)
  a3_mailtype <- predict(a3_filter,a3_va[,-58])
  # construct a confusion matrix
  a3_t16 <- table(a3_mailtype,a3_va[,58])
  # calculate misclassification rate
  a3_err_va <-c(a3_err_va,(a3_t16[1,2]+a3_t16[2,1])/sum(a3_t16))
}

# tabulating C and misclassification Error (MCE) values
a3_C_MCE_values_table <- 
  tibble(C = seq(a3_by, 5, a3_by), Validation_MCE = a3_err_va)

# extracting min MCE with its C
a3_C_MCE_min <- 
  a3_C_MCE_values_table |> 
  # equivalent to which.min(err_va)*by:
  slice_min(order_by=Validation_MCE, with_ties = FALSE) 
# optimal C
a3_C_opt <- a3_C_MCE_min$C

##### extra plot, not included in report #####
# plot(a3_C_MCE_values_table$C, a3_C_MCE_values_table$Validation_MCE,
#   type = "b", xlab = "C", ylab = "Validation error",
#   main = "SVM hyperparameter selection")
# abline(v = a3_C_opt, col = "red", lty = 2)
##### end plot #####

# training 4 SVM filters, all using the optimal C

# training using the training subset, evaluation using the validation subset
# NOT a n independent evaluation
a3_filter0 <- 
  ksvm(
    type~.,
    data=a3_tr,
    kernel="rbfdot",
    kpar=list(sigma=0.05),
    C= a3_C_opt, # avoiding recalculating C = which.min(err_va)*by,
    scaled=FALSE)

a3_mailtype0 <- predict(a3_filter0,a3_va[,-58])
a3_t0 <- table(a3_mailtype0,a3_va[,58])
# equavalent to err0 <- mean(mailtype != va$type):
a3_err0 <- (a3_t0[1,2]+a3_t0[2,1])/sum(a3_t0) 

# training using the training subset, evaluation using the test subset
a3_filter1 <- 
  ksvm(
    type~.,
    data=a3_tr,
    kernel="rbfdot",
    kpar=list(sigma=0.05),
    C=a3_C_opt,
    scaled=FALSE)

a3_mailtype1 <- predict(a3_filter1,a3_te[,-58])
a3_t1 <- table(a3_mailtype1,a3_te[,58])
a3_err1 <- (a3_t1[1,2]+a3_t1[2,1])/sum(a3_t1)

# training using the combined training+validation subsets, 
# evaluation using the test subset
a3_filter2 <- 
  ksvm(
    type~.,
    data=a3_trva,
    kernel="rbfdot",
    kpar=list(sigma=0.05),
    C=a3_C_opt,
    scaled=FALSE)

a3_mailtype2 <- predict(a3_filter2,a3_te[,-58])
a3_t2 <- table(a3_mailtype2,a3_te[,58])
a3_err2 <- (a3_t2[1,2]+a3_t2[2,1])/sum(a3_t2)

# training using the entire data set, evaluation using the test subset
# NOT a n independent evaluation
a3_filter3 <- 
  ksvm(
    type~.,
    data=a3_spam,
    kernel="rbfdot",
    kpar=list(sigma=0.05),
    C=a3_C_opt,
    scaled=FALSE)

a3_mailtype3 <- predict(a3_filter3,a3_te[,-58])
a3_t3 <- table(a3_mailtype3,a3_te[,58])
a3_err3 <- (a3_t3[1,2]+a3_t3[2,1])/sum(a3_t3)
##### extra table, used in report ##### 

a3_error_table <-  
  tibble(
    "Error0" = a3_err0, 
    "Error1" = a3_err1, 
    "Error2" = a3_err2, 
    "Error3" = a3_err3)
##### end table #####

##### Predictions #####
# indices of support vectors
a3_sv<-alphaindex(a3_filter3)[[1]]

# signed coefficients for the support vectors
a3_co<-coef(a3_filter3)[[1]]

# intercept for the decision function (b holds the negative intercept)
a3_inte<- - b(a3_filter3)

a3_k<-NULL
for(a3_i in 1:10){ # We produce predictions for just the first 10 points in the dataset.
  a3_k2<-NULL
  for(a3_j in 1:length(a3_sv)){
    a3_k2<- c(a3_k2, a3_co[a3_j] * exp(-0.05 * 
      sum((a3_spam[a3_i, -58] - a3_spam[a3_sv[a3_j], -58])^2))) # implementation
  }
  a3_k<- c(a3_k, sum(a3_k2) + a3_inte) # implementation
}

##### result comparison table #####
a3_k_kernlab <- as.numeric(
  predict(a3_filter3, a3_spam[1:10, -58], type = "decision"))

a3_manual_class <- 
  recode_values(sign(a3_k),
   1 ~ "spam",
  -1 ~ "nonspam",
   0 ~ NA_character_)

a3_comparisons_table <- 
  tibble(
  'Observation' = 1:10,
  'Actual class' = a3_spam$type[1:10],
  'Manual class' = a3_manual_class,
  'Kernlab class' = predict(a3_filter3, a3_spam[1:10, -58], type="response"),
  'Manual value' = a3_k,
  'Kernlab value' = a3_k_kernlab,
  'NumDiff' = (`Manual value` - `Kernlab value`))
##### end comparison table #####