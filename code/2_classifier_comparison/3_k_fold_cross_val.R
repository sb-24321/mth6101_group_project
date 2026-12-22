library(pROC)
library(caret)

set.seed(123)

k_fold_cross_val <- function(dataset, K = 5,
                             dataset_name = "dataset") {

  # Create stratified folds
  folds <- createFolds(
    factor(dataset$Y_true, levels = c(1, 0)),
    k = K,
    list = TRUE,
    returnTrain = FALSE
  )

  # Initialise results
  results <- data.frame(
    fold = 1:K,
    threshold = NA_real_,
    sensitivity = NA_real_,
    specificity = NA_real_,
    accuracy = NA_real_,
    balanced_accuracy = NA_real_,
    f1_score = NA_real_,
    mcc = NA_real_,
    youden = NA_real_
  )

  for (i in 1:K) {

    test_idx <- folds[[i]]

    train_data <- dataset[-test_idx, ]
    test_data <- dataset[test_idx, ]

    # ROC curve on training data
    roc_train <- roc(
      train_data$Y_true,
      train_data$Similarity,
      levels = c(0, 1),
      direction = "<",
      quiet = TRUE
    )

    # Optimal threshold using Youden's J
    best_threshold <- as.numeric(coords(
      roc_train,
      x = "best",
      best.method = "youden",
      ret = "threshold"
    )[1])

    # Predictions
    predictions <- ifelse(
      test_data$Similarity >= best_threshold,
      1, 0
    )

    actual <- test_data$Y_true

    # Confusion matrix
    TP <- sum(predictions == 1 & actual == 1)
    TN <- sum(predictions == 0 & actual == 0)
    FP <- sum(predictions == 1 & actual == 0)
    FN <- sum(predictions == 0 & actual == 1)

    # Sensitivity
    sensitivity <- if ((TP + FN) > 0) {
      TP / (TP + FN)
    } else NA_real_

    # Specificity
    specificity <- if ((TN + FP) > 0) {
      TN / (TN + FP)
    } else NA_real_

    # Accuracy
    accuracy <- (TP + TN) / length(predictions)

    # Balanced accuracy
    balanced_accuracy <- if (!is.na(sensitivity) &&
                             !is.na(specificity)) {
      (sensitivity + specificity) / 2
    } else NA_real_

    # Precision
    precision <- if ((TP + FP) > 0) {
      TP / (TP + FP)
    } else NA_real_

    # F1 score
    f1_score <- if (!is.na(precision) &&
                    !is.na(sensitivity) &&
                    (precision + sensitivity) > 0) {
      2 * (precision * sensitivity) /
        (precision + sensitivity)
    } else NA_real_

    # Matthews Correlation Coefficient
    mcc_denominator <- sqrt(
      (TP + FP) * (TP + FN) *
      (TN + FP) * (TN + FN)
    )

    mcc <- if (mcc_denominator > 0) {
      (TP * TN - FP * FN) / mcc_denominator
    } else NA_real_

    # Youden's J
    youden <- if (!is.na(sensitivity) &&
                  !is.na(specificity)) {
      sensitivity + specificity - 1
    } else NA_real_

    # Store results
    results$threshold[i] <- best_threshold
    results$sensitivity[i] <- sensitivity
    results$specificity[i] <- specificity
    results$accuracy[i] <- accuracy
    results$balanced_accuracy[i] <- balanced_accuracy
    results$f1_score[i] <- f1_score
    results$mcc[i] <- mcc
    results$youden[i] <- youden

    cat("\nFold:", i, "\n")

    print(table(
      Actual = actual,
      Predicted = predictions
    ))
  }

  # Cross-validation results
  cat("\nCross-validation results:\n")
  print(results)

  # Mean threshold
  mean_threshold <- mean(
    results$threshold,
    na.rm = TRUE
  )

  # Standard deviation of threshold
  sd_threshold <- sd(
    results$threshold,
    na.rm = TRUE
  )

  # Mean performance
  mean_performance <- colMeans(
    results[, c(
      "sensitivity",
      "specificity",
      "accuracy",
      "balanced_accuracy",
      "f1_score",
      "mcc",
      "youden"
    )],
    na.rm = TRUE
  )

  # Standard deviation of performance
  sd_performance <- sapply(
    results[, c(
      "sensitivity",
      "specificity",
      "accuracy",
      "balanced_accuracy",
      "f1_score",
      "mcc",
      "youden"
    )],
    sd,
    na.rm = TRUE
  )

  cat("\nMean threshold:\n")
  print(mean_threshold)

  cat("\nThreshold standard deviation:\n")
  print(sd_threshold)

  cat("\nMean performance:\n")
  print(mean_performance)

  cat("\nPerformance standard deviation:\n")
  print(sd_performance)

  # Final threshold using complete dataset
  roc_final <- roc(
    dataset$Y_true,
    dataset$Similarity,
    levels = c(0, 1),
    direction = "<",
    quiet = TRUE
  )

  final_threshold <- as.numeric(coords(
    roc_final,
    x = "best",
    best.method = "youden",
    ret = "threshold"
  )[1])

  cat("\nFinal threshold:\n")
  print(final_threshold)

  # Create output directory
  folder_path <- "./outputs/2_classifier_comparison_outputs"

  dir.create(
    folder_path,
    recursive = TRUE,
    showWarnings = FALSE
  )

  # Save fold-level results
  write.csv(
    results,
    file.path(
      folder_path,
      paste0(dataset_name, "_fold_results.csv")
    ),
    row.names = FALSE
  )

  # Summary results
  summary_results <- data.frame(
    mean_threshold = mean_threshold,
    sd_threshold = sd_threshold,
    final_threshold = final_threshold,

    mean_sensitivity = mean_performance["sensitivity"],
    sd_sensitivity = sd_performance["sensitivity"],

    mean_specificity = mean_performance["specificity"],
    sd_specificity = sd_performance["specificity"],

    mean_accuracy = mean_performance["accuracy"],
    sd_accuracy = sd_performance["accuracy"],

    mean_balanced_accuracy = mean_performance["balanced_accuracy"],
    sd_balanced_accuracy = sd_performance["balanced_accuracy"],

    mean_f1_score = mean_performance["f1_score"],
    sd_f1_score = sd_performance["f1_score"],

    mean_mcc = mean_performance["mcc"],
    sd_mcc = sd_performance["mcc"],

    mean_youden = mean_performance["youden"],
    sd_youden = sd_performance["youden"]
  )

  # Save summary results
  write.csv(
    summary_results,
    file.path(
      folder_path,
      paste0(dataset_name, "_summary.csv")
    ),
    row.names = FALSE
  )

}

LL_sim <- read.csv("code/APPENDIX_CODE/outputs/1_binary_classifier/left_left_similarities.csv")
RL_sim <- read.csv("code/APPENDIX_CODE/outputs/1_binary_classifier/right_left_similarities.csv")

k_fold_cross_val(LL_sim, dataset_name = 'left_left')
k_fold_cross_val(RL_sim, dataset_name = 'right_left')
