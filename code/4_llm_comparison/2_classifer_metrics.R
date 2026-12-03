#' From 1_classifier_samples, we created a table which compared the true value to the values
#' given by the LLM classifier and our own classifiers with different thresholds. Now, we
#' want to judge how effectively each classifier performs.

filepath <- "./outputs/4_classifier_comparison/"
filename <- "comparisons.csv"

# Retrieve the data, remove the unnecessary columns.
classifier_results <- read.csv(paste0(filepath, filename))[-c(1, 2)]

y_true <- as.numeric(classifier_results[,1])
classifier_results <- classifier_results[-1]
classifier_names <- colnames(classifier_results)

comparison_table <- data.frame(
                                  Type = character(),
                                  True_Positive_Rate  = numeric(),
                                  False_Positive_Rate = numeric(),
                                  False_Negative_Rate = numeric(),
                                  True_Negative_Rate  = numeric(),
                                  Precision = numeric(),
                                  Negative_predictive_value = numeric(),
                                  F1_score   = numeric(),
                                  Accuracy   = numeric(),
                                  Error_rate = numeric()
 
)

for (i in seq_along(classifier_names)){

  y_pred <- as.numeric(classifier_results[,i])

  confusion_mat <- table(
                         Actual = factor(y_true, levels = c(1, 0)),
                         Predicted = factor(y_pred, levels = c(1, 0))
  )

  # Measure Performance.
  TP <- confusion_mat[1]
  FP <- confusion_mat[2]
  FN <- confusion_mat[3]
  TN <- confusion_mat[4]

  P <- TP + FN
  N <- FP + TN

  recall <- TP/P
  precision <- TP/(TP+FP)

  comparison_table <- rbind(comparison_table, data.frame(
                                                         Type = classifier_names[i],
                                                         True_Positive_Rate  = TP/P,
                                                         False_Positive_Rate = FP/N,
                                                         False_Negative_Rate = FN/P,
                                                         True_Negative_Rate  = TN/N,
                                                         Precision = precision,
                                                         Negative_predictive_value = TN/(TN + FN),
                                                         F1_score   = 2*((precision * recall)/(precision + recall)),
                                                         Accuracy   = (TP + TN)/(P + N),
                                                         Error_rate = (FP + FN)/(P + N)
  
                                                         ))

}

# Save the results to a CSV file
filepath <- "./outputs/4_classifier_comparison/"
filename <- "compare_performance.csv"

dir.create(filepath, showWarnings = FALSE, recursive = TRUE)

write.csv(
          comparison_table,
          paste0(filepath, filename),
          row.names = FALSE
)



