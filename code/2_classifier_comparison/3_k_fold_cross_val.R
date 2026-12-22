library(pROC) # For creating the folds in the data.

source("code/0_load_data.R")

set.seed(123)

# Creates the k-folds in our dataset.
K <- 5
folds <- sample(
  rep(1:K, length.out = nrow(features))
)

# Creates the results  table.
results <- data.frame(
  fold = 1:K,
  threshold = numeric(),
  sensitivity = numeric(),
  specificity = numeric(),
  accuracy = numeric(),
  youden = numeric()
)

for (i in 1:K) {
  
  # Split dataset
  train_data <- dataset[folds != i, ]
  test_data  <- dataset[folds == i, ]

  # Find ROC curve on training data
  roc_train <- roc(
    train_data$label,
    train_data$similarity,
    levels = c(0, 1),
    direction = "<"
  )

  # Find optimal threshold using Youden's J
  best_threshold <- coords(
    roc_train,
    x = "best",
    best.method = "youden",
    ret = "threshold"
  )

  # Apply threshold to validation data
  predictions <- ifelse(
    test_data$similarity >= best_threshold,
    1, 0
  )

  # Calculate confusion matrix components
  TP <- sum(predictions == 1 & test_data$label == 1)
  TN <- sum(predictions == 0 & test_data$label == 0)
  FP <- sum(predictions == 1 & test_data$label == 0)
  FN <- sum(predictions == 0 & test_data$label == 1)

  # Calculate metrics
  sensitivity <- TP / (TP + FN)
  specificity <- TN / (TN + FP)
  accuracy <- (TP + TN) / length(predictions)

  # Store results
  results$threshold[i] <- best_threshold
  results$sensitivity[i] <- sensitivity
  results$specificity[i] <- specificity
  results$accuracy[i] <- accuracy
  results$youden[i] <- sensitivity + specificity - 1
}

print(results)
mean(results$threshold)

colMeans(
  results[, c(
    "sensitivity",
    "specificity",
    "accuracy",
    "youden"
  )],
  na.rm = TRUE
)

roc_final <- roc(
  dataset$label,
  dataset$similarity,
  levels = c(0, 1),
  direction = "<"
)

final_threshold <- coords(
  roc_final,
  x = "best",
  best.method = "youden",
  ret = "threshold"
)

print(final_threshold)
