# Lab 2 Assignment 2
library(tidyverse)
library(tree)
# library(rpart)
# library(rpart.plot)

################################################################################
# references
# data set splitting: Lecture 1a slide 26 and Lecture 2a slide 20
# decision tree fitting: lecture 2b block 1 slides 23-25
# pruning: lecture 2b block 1 slides 27-28

################################################################################
# # bank client data:
# 1 - age (numeric)
# 2 - job : type of job (categorical: 'admin.','blue-
# collar','entrepreneur','housemaid','management','retired','self-
# employed','services','student','technician','unemployed','unknown')
# 3 - marital : marital status (categorical: 'divorced','married','single','unknown'; note:
#                                 'divorced' means divorced or widowed)
# 4 - education (categorical:
#                  'basic.4y','basic.6y','basic.9y','high.school','illiterate','professional.course','university.degree'
#                ,'unknown')
### !5 - default: has credit in default? (categorical: 'no','yes','unknown')
# 5 - balance:
# 6 - housing: has housing loan? (categorical: 'no','yes','unknown')
# 7 - loan: has personal loan? (categorical: 'no','yes','unknown')
#
# # related to the last contact of the current campaign:
### !8 - contact: contact communication type (categorical: 'cellular','telephone')
# 8 - contact: contact communication type (categorical: 'unknown', cellular','telephone')
# 9 - day: (numeric) date of month
### !10 - day_of_week: last contact day of the week (categorical: 'mon','tue','wed','thu','fri')
# 10 - month: last contact month of year (categorical: 'jan', 'feb', 'mar', ..., 'nov', 'dec')
# 11 - duration: last contact duration, in seconds (numeric). Important note: this attribute
# highly affects the output target (e.g., if duration=0 then y='no'). Yet, the duration is not
# known before a call is performed. Also, after the end of the call y is obviously known. Thus,
# this input should only be included for benchmark purposes and should be discarded if the
# intention is to have a realistic predictive model.
#
# # other attributes:
# 12 - campaign: number of contacts performed during this campaign and for this client
# (numeric, includes last contact)
# 13 - pdays: number of days that passed by after the client was last contacted from a
# previous campaign (numeric; 999 means client was not previously contacted)
# 14 - previous: number of contacts performed before this campaign and for this client
# (numeric)
### !15 - poutcome: outcome of the previous marketing campaign (categorical:
#                                                              'failure','nonexistent','success')
# 15 - poutcome: outcome of the previous marketing campaign (categorical:
#                                                             'unknown', 'failure','other','success')
# Output variable (target):
#   y - has the client subscribed a term deposit? (binary: 'yes','no')

################################################################################
##### data import #####

# read data from file
a2_bankdata_raw <- read.csv2("data/bank-full.csv")

# any NA:s?
if (anyNA(a2_bankdata_raw)) {
  message("NA:s in table")
}

# checking categorical values
a2_bankdata_raw |>
  select(where(is.character) | where(is.factor)) |>
  map(unique)

a2_bankdata_raw |>
  select(where(is.character) | where(is.factor)) |>
  purrr::map(unique)

a2_bankdata <-
  a2_bankdata_raw |>
  # convert categorical features to factors
  mutate(
  job = factor(job, levels =c('admin.','blue-collar','entrepreneur','housemaid',
                                 'management','retired','self-employed','services',
                                 'student','technician','unemployed','unknown')),
  marital = factor(marital, levels = c('divorced','married','single','unknown')),
  education = factor(education, levels = c('primary', 'secondary', 'tertiary', 'unknown')),
  default = factor(default, levels = c('no','yes','unknown')),
  housing = factor(housing, levels = c('no','yes','unknown')),
  loan = factor(loan, levels = c('no','yes','unknown')),
  contact = factor(contact, levels = c('unknown', 'cellular','telephone')),
  month = factor(month, levels = tolower(month.abb)),
  poutcome = factor(poutcome, levels = c('unknown','failure','other','success')),
  y = factor (y, levels = c('no','yes'))) |>
  # removing duration since it is not known beforehand
  select(-duration)

################################################################################
##### data overview, categorical features #####

# a2_factor_features_with_y <-
#   a2_bankdata |>
#   select(where(is.factor)) |>
#   pivot_longer(cols = -y,
#              names_to = "Measure",
#              values_to = "Value",
#              values_transform = list(Value = as.character))
#
# a2_factor_features_with_y |>
#   filter(!(Measure == "job")) |>
#   ggplot() +
#   aes(x = Value, fill = y) +
#   geom_bar() +
#   theme_bw() +
#   theme(axis.text.x = element_text(size = 6)) +
#   scale_fill_manual(labels = c("No", "Yes"),
#                     values = c("darkorange", "purple")) +
#   facet_wrap( ~ Measure, scales = "free_x", ncol = 2)
#
# a2_factor_features_with_y |>
#   filter(Measure == "job") |>
#   ggplot() +
#   aes(x = Value, fill = y) +
#   geom_bar() +
#   theme_bw() +
#   theme(axis.text.x = element_text(size = 6, angle=45, vjust = 0.6)) +
#   scale_fill_manual(labels = c("No", "Yes"),
#                     values = c("darkorange", "purple")) +
#   facet_wrap( ~ Measure, scales = "free_x", ncol = 2)

################################################################################
##### split into train, validate and test data sets
# as described in Lecture 1a slide 26 and Lecture 2a slide 20

a2_n <- dim(a2_bankdata)[1]
set.seed(12345)
a2_id <- sample(1:a2_n, floor(a2_n*0.4))
a2_train <- a2_bankdata[a2_id,]
a2_id1 <- setdiff(1:a2_n, a2_id)
set.seed(12345)
a2_id2 <- sample(a2_id1, floor(a2_n*0.3))
a2_valid <- a2_bankdata[a2_id2,]
a2_id3 <- setdiff(a2_id1,a2_id2)
a2_test <- a2_bankdata[a2_id3,]

a2_total_obs <- nrow(a2_bankdata)
a2_partitions <-
  map(list(a2_train, a2_valid, a2_test), \(x) list(n=nrow(x), prop=nrow(x)/a2_total_obs)) |>
  set_names(c("train", "valid", "test"))

################################################################################
##### 2 - decision tree fitting

a2_proportions <- prop.table(table(a2_train$y))

##### 2a) ##### ----------------------------------------------------------------
# default settings: mincut = 5, minsize = 10, mindev = 0.01

### training data
# fitting on training data
a2_2a_treefit <-
  tree(y ~ ., data = a2_train)

# summary and plot
a2_2a_summary <-  summary(a2_2a_treefit)
a2_2a_summary

plot(a2_2a_treefit)
text(a2_2a_treefit, pretty = 0)

a2_2a_treefit

# misclassification rate
a2_2a_mcr_train <- misclass_rate(a2_2a_treefit, a2_train)

### validation data
# prediction, misclassification rate, and confusion matrix

a2_2a_pred_valid <-
  predict(a2_2a_treefit, newdata = a2_valid, type = "class")

# misclassification rate
a2_2a_mcr_valid <- misclass_rate(a2_2a_treefit, a2_valid)

a2_2a_confusion_valid <-
  table(Observed = a2_valid$y,Predicted = a2_2a_pred_valid)

##### 2b) ##### ----------------------------------------------------------------
# settings: minsize = 7000

### training data
# fitting on training data
set.seed(12345)
a2_2b_treefit <-
  tree(y ~ .,data = a2_train,
       control = tree.control(nobs = nrow(a2_train), minsize = 7000))

# summary and plot
a2_2b_summary <-  summary(a2_2b_treefit)
a2_2b_summary

plot(a2_2b_treefit)
text(a2_2b_treefit, pretty = 0)

a2_2b_treefit

# misclassification rate
a2_2b_mcr_train <- misclass_rate(a2_2b_treefit, a2_train)
a2_naive_classifier_2b_train <- prop.table(table(a2_train$y))

### validation data
# prediction, misclassification rate, and confusion matrix

a2_2b_pred_valid <-
  predict(a2_2b_treefit, newdata = a2_valid, type = "class")

# misclassification rate
a2_2b_mcr_valid <- misclass_rate(a2_2b_treefit, a2_valid)

a2_2b_confusion_valid <-
  table(Observed = a2_valid$y,Predicted = a2_2b_pred_valid)
a2_2b_confusion_valid


# a2_prob_2a_valid <-
#   predict(a2_2a_treefit,newdata = a2_valid, type = "vector")
#
# a2_prob_2b_valid <- predict(a2_2b_treefit,newdata = a2_valid,type = "vector")
#
# sum(a2_prob_2a_valid[, "yes"] != a2_prob_2b_valid[, "yes"])




##### 2c) ##### ----------------------------------------------------------------
# settings: mindev = 0.0005

### training data
# fitting on training data

set.seed(12345)
a2_2c_treefit <-
  tree(y ~ .,data = a2_train,
       control = tree.control(nobs = nrow(a2_train), mindev = 0.0005))

a2_2c_summary <- summary(a2_2c_treefit)
a2_2c_summary

a2_2c_treefit

# summary and plot
a2_2c_summary <-  summary(a2_2c_treefit)
a2_2c_summary

# plot(a2_2c_treefit)
# text(a2_2c_treefit, pretty = 0)

a2_2c_treefit

# misclassification rate
a2_2c_mcr_train <- misclass_rate(a2_2c_treefit, a2_train)


### validation data
# prediction, misclassification rate, and confusion matrix

# prediction (class labels)
a2_2c_pred_valid <-
  predict(a2_2c_treefit, newdata = a2_valid, type = "class")

# misclassification rate
a2_2c_mcr_valid <- misclass_rate(a2_2c_treefit, a2_valid)

a2_2c_confusion_valid <-
  table(Observed = a2_valid$y,Predicted = a2_2c_pred_valid)
a2_2c_confusion_valid


################################################################################
##### 3 - decision tree pruning


# using the resulting tree from task 2c
a2_3_prune <-
  prune.tree(a2_2c_treefit)


a2_3_prune_tib <-
  tibble(leaves = a2_3_prune$size,
         deviance = a2_3_prune$dev,
         alpha = a2_3_prune$k)
a2_3_prune_tib

# limiting to trees with max 50 leaves
a2_3_prune50_tib <-
  a2_3_prune_tib |>
  # limiting sizes to 2 to 50
  # predict() does not accept a single-node tree)
  filter((leaves <= 50) & (leaves>1))

a2_3_prune50_tib

# extracting tree sizes as a numerical vector
a2_3_tree_sizes <-
  a2_3_prune50_tib |>
  select(leaves) |>
  pull()

a2_3_deviances <-
  map(a2_3_tree_sizes,
      \(x) a2_pruned_deviances(tree = a2_2c_treefit,
                           requested_treesize = x,
                           newdata = a2_valid)) |>
  list_rbind() # list -> tibble

# check if returned leaves == requested
all(a2_3_deviances$leaves_requested == a2_3_deviances$leaves_requested)

# simplify deviance tibble

a2_3_deviances <-
  a2_3_deviances |>
  select(-leaves_requested) |>
  rename(leaves = leaves_returned)

# find optimal tree size
a2_3_optimal_size <-
  a2_3_deviances |>
  arrange(leaves) |>
  slice_min(valid_deviance, n = 1, with_ties = FALSE) |>
  pull(leaves)

# check if sing the deviance means changes the optimal tree size
a2_3_optimal_size_mean_deviance <-
  a2_3_deviances |>
  arrange(leaves) |>
  slice_min(valid_deviance_mean, n = 1, with_ties = FALSE) |>
  pull(leaves)

all(a2_3_optimal_size==a2_3_optimal_size_mean_deviance)

# plot
a2_3_deviance_plot <-
  a2_3_deviances |>
  rename(Training = train_deviance, Validation = valid_deviance) |>
  pivot_longer(cols = -leaves,  names_to= "measure", values_to = "value") |>
  mutate(measure_type = ifelse((measure == "Training") | (measure == "Validation"),
                               "Total deviance", "Deviance per observation")) |>
  mutate(measure = replace_when(measure,
                                measure == "train_deviance_mean" ~ "Training",
                                measure == "valid_deviance_mean" ~ "Validation")) |>
  ggplot()+
  aes(x = leaves, y = value, colour = measure) +
  geom_line() +
  geom_point(size = 1.5) +
  geom_vline(
    xintercept = a2_3_optimal_size,
    linetype = "dashed"
  ) +
  scale_x_continuous(breaks = seq(0, 50, 5)) +
  scale_color_manual(values = c("Training" ="darkorange", "Validation" ="darkorchid3"))+
  labs(
    x = "Number of terminal nodes",
    y = "Deviance",
    colour = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  facet_wrap( ~ measure_type, scales = "free_y")


# extract the optimal (sub-)tree
a2_3_optimal_tree <-
  prune.tree(a2_2c_treefit, best = a2_3_optimal_size)

summary(a2_3_optimal_tree)

a2_3_optimal_tree

# plot of optimal tree
plot(a2_3_optimal_tree, type = "unif")
text(a2_3_optimal_tree, pretty = 1, cex = 0.5)


# searching for the most important variables
# and information about/from the tree structure
a2_3_leaf_info <-
  a2_3_optimal_tree$frame |>
  filter(var == "<leaf>") |>
  transmute(
    n = n,
    deviance = dev,
    predicted = yval,
    p_no = yprob[, "no"],
    p_yes = yprob[, "yes"])

a2_3_leaf_info |>
  mutate(leaf = reorder(seq_len(n()), p_yes)) |>
  ggplot(aes(x = leaf, y = p_yes, fill = predicted)) +
  geom_col() +
  geom_hline(yintercept = 0.5, linetype = "dashed") +
  labs(
    x = "Terminal node",
    y = "Estimated subscription probability",
    fill = "Predicted class"
  ) +
  theme_minimal()

################################################################################
##### 4

# using the chosen optimal tree to predict on test data
a2_4_pred_test <- predict(a2_3_optimal_tree,newdata = a2_test, type = "class")

a2_4_confusion_matrix <-
  table(  Observed = factor(a2_test$y, levels = c("yes", "no")),
          Predicted = factor(a2_4_pred_test, levels = c("yes", "no")))

a2_4_confusion_matrix

a2_4_TP <- a2_4_confusion_matrix["yes", "yes"]
a2_4_FN <- a2_4_confusion_matrix["yes", "no"]
a2_4_FP <- a2_4_confusion_matrix["no", "yes"]
a2_4_TN <- a2_4_confusion_matrix["no", "no"]

a2_4_TP_FN_FP_TN <-
  c(TP = a2_4_TP, FN = a2_4_FN, FP = a2_4_FP, TN = a2_4_TN)

# accuracy
a2_4_accuracy <-
  (a2_4_TN+a2_4_TP)/sum(a2_4_TP+a2_4_TN+a2_4_FP+a2_4_FN)

# precision (= PPV)
a2_4_precision <-  a2_4_TP/(a2_4_TP+a2_4_FP)

# Sensitivity (= recall) and specificity
a2_4_sens <-
  a2_4_TP/(a2_4_TP+a2_4_FN)
a2_4_spec <-
  a2_4_TN/(a2_4_TN+a2_4_FP)

# The model has a rather good precision but the recall is really low.

# F1 score (harmonic mean)
# 2*precision*Recall/(precision+recall) = 2*TP/(2*TP+FP+FN)
a2_4_F1 <-
  2*a2_4_precision*a2_4_sens/(a2_4_precision+a2_4_sens)

# F1 is the better measure fo this situation since it is less influenced by the
# high proportion of negatives in data (accuracy is more so).

################################################################################
##### 5 New decision threshold derived from a loss matrix

# The loss matrix given means the cost of FP is five times as high as the
# cost of a FN prediction. The respective loss incurs complementary probability,
# the conditional probabilities, p and 1-p. The alternatives are equally costly
# when 1-p = 5p, which solves to p = 1/6, which is then the new classification threshold.

# probabilities (of "yes") for each observation
a2_5_prob_test <-
  predict(a2_3_optimal_tree,newdata = a2_test,type = "vector")[, "yes"]

a2_5_prob_test

# applying the new classification threshold
a2_5_pred_test <- if_else(a2_5_prob_test > 1/6, "yes", "no")

# confusion matrix for test data
a2_5_confusion_matrix <-
  table(Observed = factor(a2_test$y, levels = c("yes", "no")),
        Predicted = factor(a2_5_pred_test, levels = c("yes", "no")))

a2_build_confusion_matrix(list(a2_valid$y,a2_2a_pred_valid))

a2_5_TP <- a2_5_confusion_matrix["yes", "yes"]
a2_5_FN <- a2_5_confusion_matrix["yes", "no"]
a2_5_FP <- a2_5_confusion_matrix["no", "yes"]
a2_5_TN <- a2_5_confusion_matrix["no", "no"]

a2_5_TP_FN_FP_TN <-
  c(TP = a2_5_TP, FN = a2_5_FN, FP = a2_5_FP, TN = a2_5_TN)

# accuracy
a2_5_accuracy <-
  (a2_5_TN+a2_5_TP)/sum(a2_5_TP+a2_5_TN+a2_5_FP+a2_5_FN)

# precision (= PPV)
a2_5_precision <-  a2_5_TP/(a2_5_TP+a2_5_FP)

# Sensitivity (= recall) and specificity
a2_5_sens <-
  a2_5_TP/(a2_5_TP+a2_5_FN)
a2_5_spec <-
  a2_5_TN/(a2_5_TN+a2_5_FP)

# The model has a rather good precision but the recall is really low.

# F1 score (harmonic mean)
# 2*precision*Recall/(precision+recall) = 2*TP/(2*TP+FP+FN)
a2_5_F1 <-
  2*a2_5_precision*a2_5_sens/(a2_5_precision+a2_5_sens)


################################################################################
##### ROC curve

# reusing probabilities from task 5 for the decision tree model
a2_6_tree_probs <- a2_5_prob_test

# fitting a logistic regression model
a2_6_logfit <- glm(y ~ .,data = a2_train,family = binomial(link = "logit"))

# checking levels order (glm() models the probability of the second factor level)
levels(a2_train$y)

# predicting on test data with the logistic model
a2_6_log_probs <- predict(a2_6_logfit,newdata = a2_test,type = "response")

# thresholds as specified
a2_6_thresholds <-
  seq(from = 0.05, to = 0.95, by = 0.05)

# decision tree ROC table
a2_6_tree_roc <-
  map(a2_6_thresholds,
      \(x) a2_build_ROC_table(
        obs = a2_test$y,
        probs = a2_6_tree_probs,
        threshold = x)) |>
  list_rbind()

# logistic regression ROC table
a2_6_log_roc <-
  map(a2_6_thresholds,
      \(x) a2_build_ROC_table(
        obs=a2_test$y,
        probs=a2_6_log_probs,
        threshold = x)) |>
  list_rbind()

# ROC tables combined
a2_6_roc <-
  bind_rows(
  "Decision tree" = a2_6_tree_roc,
  "Logistic regression" = a2_6_log_roc,
  .id = "model")

a2_6_roc

# combined ROC plot
a2_6_ROC_plot <-
  a2_6_roc |>
  ggplot() +
  aes(x = FPR, y = TPR, colour = model) +
  geom_abline(
    intercept = 0, slope = 1,
    linetype = "dashed",colour = "grey50") +
  geom_line() +
  geom_point() +
  coord_equal( xlim = c(0, 1), ylim = c(0, 1)) +
  scale_color_manual(values = c("Decision tree" = "maroon2",
                                "Logistic regression" = "royalblue"))+
  labs(
    x = "False positive rate",
    y = "True positive rate",
    colour = "Model"
  ) +
  theme_minimal()

################################################################################
##### Precision-Recall curve

# PR baseline = Positive-class prevalence
a2_6_pr_baseline <- mean(a2_test$y == "yes")

# decision tree PR table
a2_6_tree_PR <-
  map(a2_6_thresholds,
      \(x) a2_build_PR_table(
        obs = a2_test$y,
        probs = a2_6_tree_probs,
        threshold = x)) |>
  list_rbind()

# logistic regression PR table
a2_6_log_PR <-
  map(a2_6_thresholds,
      \(x) a2_build_PR_table(
        obs=a2_test$y,
        probs=a2_6_log_probs,
        threshold = x)) |>
  list_rbind()


# PR tables combined
a2_6_PR <-
  bind_rows(
    "Decision tree" = a2_6_tree_PR,
    "Logistic regression" = a2_6_log_PR,
    .id = "model") |>
  rename(Precision = PPV, Recall = TPR)

a2_6_PR

# combined PR plot
a2_6_PR_plot <-
  a2_6_PR |>
  filter(!is.na(Precision)) |>
  ggplot() +
  aes(x = Recall, y = Precision, colour = model) +
  geom_hline(
    yintercept = a2_6_pr_baseline,
    linetype = "dashed",
    colour = "grey50") +
  geom_path() +
  geom_point() +
  coord_equal( xlim = c(0, 1), ylim = c(0, 1)) +
  scale_color_manual(values = c("Decision tree" = "maroon2",
                                "Logistic regression" = "royalblue"))+
  labs(
    x = "Recall",
    y = "Precision",
    colour = "Model"
  ) +
  theme_minimal()



