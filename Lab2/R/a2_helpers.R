# helpers

# determining the misclassification rate
misclass_rate <- function(model, data) {
  pred <- predict(model, newdata = data, type = "class")
  mean(pred != data$y)
}


# computing deviance for training and validation data
# for a decision tree
a2_pruned_deviances <- function(tree, requested_treesize, newdata){
  pruned_tree <- prune.tree(tree, best = requested_treesize)

  pred_valid <- predict(pruned_tree, newdata = newdata, type = "tree")

  deviances <-
    tibble(leaves_requested = requested_treesize,
           leaves_returned = summary(pruned_tree)$size,
           train_deviance = deviance(pruned_tree),
           valid_deviance = deviance(pred_valid),
           # adding mean deviances since train and valid data sets differ in size
           train_deviance_mean = train_deviance/a2_partitions[["train"]]$n,
           valid_deviance_mean = valid_deviance/a2_partitions[["valid"]]$n)
  return(deviances)
}


a2_predict_on_probs <- function(obs, probs, threshold){

  predictions <- if_else( probs> threshold, "yes", "no")
  return(list(pred = predictions, obs = obs))
}

a2_build_confusion_matrix <-  function(obs_pred){
  confusion <- table(
    Observed = factor(obs_pred[["obs"]], levels = c("yes", "no")),
    Predicted = factor(obs_pred[["pred"]], levels = c("yes", "no"))  )
  return(confusion)
}

a2_confusion_counts <- function(confusion){
  counts <-
    list(
      "TP" = confusion["yes", "yes"],
      "FN" = confusion["yes", "no"],
      "FP" = confusion["no", "yes"],
      "TN" = confusion["no", "no"])
return(counts)
}

a2_classification_rates <- function(confusion_counts){
  TP <- confusion_counts[["TP"]]
  FN <- confusion_counts[["FN"]]
  FP <- confusion_counts[["FP"]]
  TN <- confusion_counts[["TN"]]
  Pos <-  TP+FN
  Neg <- TN+FP
  n = TP+FN+FP+TN

  rates <-
    list(
      TPR = TP/Pos, # = sensitivity, recall
      FPR = FP/Neg,
      TNR = TN/Neg,  # = specificity
      MCR = (FN+FP)/n, # Misclassification rate
      Acc = (TP+TN)/n, # Accuracy = 1 - MCR
      PPV = if_else((TP+FP > 0), TP/(TP+FP), NA)) # Precision
  return(rates)
}

a2_build_ROC_table <- function(obs, probs, threshold)
{
  points <-
    a2_predict_on_probs(obs,probs, threshold) |>
    a2_build_confusion_matrix() |>
    a2_confusion_counts() |>
    a2_classification_rates() |>
    as_tibble() |>
    select(TPR, FPR) |>
    mutate(threshold = threshold, .before = TPR)

  return(points)
}

a2_build_PR_table <- function(obs, probs, threshold)
{
  points <-
    a2_predict_on_probs(obs,probs, threshold) |>
    a2_build_confusion_matrix() |>
    a2_confusion_counts() |>
    a2_classification_rates() |>
    as_tibble() |>
    select(TPR, PPV) |>
    mutate(threshold = threshold, .before = TPR)

  return(points)
}
