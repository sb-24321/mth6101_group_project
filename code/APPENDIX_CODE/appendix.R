#' This is the complete code in a single file. It should work and store everything within
#' this directory. In other words it should be self contained.


##########################################################################################
# 0 Load dataset and required packages 
##########################################################################################

features <- read.csv('ZakynthosTurtles_MegaDescriptor_features.csv') 

library(lsa)   # Contains the cosine function, calculates the cosine similarity.
library(dplyr) # Table manipulation. 
library(pROC)  # Used for creating the ROC curve.

##########################################################################################
# 1 Binary Classifier 
##########################################################################################
# > Create the binary classifier.
# > Create and save the confusion matrix. 
# > Calculate and save the classifier performance for a threshold.

#' Calculates the cosine similarities.
similarities <- function(orientation_1, orientation_2) {

  # Separate the images according to their orientations
  data_1 <- filter(features, orientation == orientation_1)
  data_2 <- filter(features, orientation == orientation_2)

  # Create an empty results table
  results <- data.frame(
    Turtle_1 = character(),
    Turtle_2 = character(),
    Date_1 = character(),
    Date_2 = character(),
    Orientation_1 = character(),
    Orientation_2 = character(),
    Similarity = numeric(),
    Y_true = numeric()
  )

  # Compare all eligible image pairs
  for (i in seq_len(nrow(data_1))) {

    for (j in seq_len(nrow(data_2))) {

      # For LL comparisons, avoid comparing an image with itself
      # or counting the same pair twice.
      if (orientation_1 == orientation_2 && j <= i) {
        next
      }

      # Extract the dates
      date_1 <- as.character(data_1$date[i])
      date_2 <- as.character(data_2$date[j])

      # Only compare images taken in different years
      if (substr(date_1, 1, 4) != substr(date_2, 1, 4)) {

        # Extract turtle identities
        identity_1 <- as.character(data_1$identity[i])
        identity_2 <- as.character(data_2$identity[j])
        y_true <- as.integer(identity_1 == identity_2)

        # Extract the feature vectors (columns 5 onwards)
        features_1 <- as.numeric(
          unlist(data_1[i, 5:ncol(data_1)], use.names = FALSE)
        )

        features_2 <- as.numeric(
          unlist(data_2[j, 5:ncol(data_2)], use.names = FALSE)
        )

        # Calculate cosine similarity
        similarity <- as.numeric(
          lsa::cosine(features_1, features_2)
        )

        # Add the results to the results table
        results <- rbind(results, data.frame(
          Turtle_1 = identity_1,
          Turtle_2 = identity_2,
          Date_1 = date_1,
          Date_2 = date_2,
          Orientation_1 = orientation_1,
          Orientation_2 = orientation_2,
          Similarity = similarity,
          Y_true = y_true
        ))
      }
    }
  }

  # Save the results to a CSV file
  filepath <- paste0("outputs/1_binary_classifier/")
  filename <- paste0("/", orientation_1, "_", orientation_2, "_similarities.csv")

  dir.create(filepath, showWarnings = FALSE, recursive = TRUE)

  write.csv(
            results,
            paste0(filepath, filename),
            row.names = FALSE
  )

}

classify <- function(data, threshold){
  data$Y_pred <- ifelse(data$Similarity > threshold, 1, 0)
  data$Y_true <- ifelse(data$Turtle_1 == data$Turtle_2, 1, 0)
  classified <- data[, c("Y_true", "Y_pred")]

  # Save the results to a CSV file
  filepath <- paste0("outputs/1_binary_classifier/", 
                     data$Orientation_1[1], 
                     "_", data$Orientation_2[1],
                     "_threshold_", threshold)
  filename <- paste0("/predicted.csv")

  dir.create(filepath, showWarnings = FALSE, recursive = TRUE)

  write.csv(
            classified,
            paste0(filepath, filename),
            row.names = FALSE
  )

  confusion_mat <- table(
    Actual = factor(classified$Y_true, levels = c(1, 0)),
    Predicted = factor(classified$Y_pred, levels = c(1, 0))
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

  performance_details <- data.frame(
                                    True_Positive_Rate  = TP/P,
                                    False_Positive_Rate = FP/N,
                                    False_Negative_Rate = FN/P,
                                    True_Negative_Rate  = TN/N,
                                    Precision = precision,
                                    Negative_predictive_value = TN/(TN + FN),
                                    F1_score   = 2*((precision * recall)/(precision + recall)),
                                    Accuracy   = (TP + TN)/(P + N),
                                    Error_rate = (FP + FN)/(P + N)
  )

  filename <- paste0("/confusion_matrix.csv")
  dir.create(filepath, showWarnings = FALSE, recursive = TRUE)
  write.csv(confusion_mat, paste0(filepath, filename), row.names = FALSE)
  
  filename <- paste0("/classifier_performance.csv")
  dir.create(filepath, showWarnings = FALSE, recursive = TRUE)
  write.csv(performance_details, paste0(filepath, filename), row.names = FALSE)
}


cat("\n\nStarted calculating similarities\n")
#similarities("left", "left")
#similarities("right", "left")
cat("Finished calculating similarities\n\n")

#' Using the similarity values, we can now test against different thresholds. 
LL_sim <- read.csv("outputs/1_binary_classifier/left_left_similarities.csv")
RL_sim <- read.csv("outputs/1_binary_classifier/right_left_similarities.csv")

cat("Testing a default threshold of 0.5\n")
#classify(data = LL_sim, threshold = 0.5)
#classify(data = RL_sim, threshold = 0.5)
cat("Tested a default threshold of 0.5\n\n")

##########################################################################################
# 2 Classifer Comparison and Optimising Threshold 
##########################################################################################
# > Create the ROC curves for both classifiers.
# > Compare both classifiers against each other.
# > Find the value of the best threshold.

roc_auc <- function(){
  
  # Read the saved similarities (threshold-independent)
  ll <- read.csv("outputs/1_binary_classifier/left_left_similarities.csv")
  rl <- read.csv("outputs/1_binary_classifier/right_left_similarities.csv")

  roc_ll <- roc(response = ll$Y_true, predictor = ll$Similarity,
                levels = c(0, 1), direction = "<")

  roc_rl <- roc(response = rl$Y_true, predictor = rl$Similarity,
                levels = c(0, 1), direction = "<")
  
  ci_ll <- ci.auc(roc_ll)
  ci_rl <- ci.auc(roc_rl)

  auc_table <- data.frame(
    Classifier = c("Left-Left", "Right-Left"),
    AUC        = c(as.numeric(auc(roc_ll)), as.numeric(auc(roc_rl))),
    CI_lower   = c(ci_ll[1], ci_rl[1]),
    CI_upper   = c(ci_ll[3], ci_rl[3])
  )

  # Test whether the AUCs differ significantly.
  # Unpaired: the two classifiers are evaluated on different sets of pairs.
  auc_test <- roc.test(roc_ll, roc_rl, paired = FALSE)

  # Plot both ROC curves on the same graph and save as png.
  filepath <- paste0("./outputs/2_roc_auc")
  dir.create(filepath, showWarnings = FALSE, recursive = TRUE)
  png(paste0(filepath, "/roc_curves.png"), width = 1600, height = 1600, res = 250)
  plot(roc_ll, col = "#1f77b4", lwd = 2, legacy.axes = TRUE,
       main = "ROC curves: Left-Left vs Right-Left")
  plot(roc_rl, col = "#d62728", lwd = 2, lty = 2, add = TRUE)


  # Get the data from the classifiers.
  # Iterate through all the folders and extract the data from all the various classifiers.
  folders <- basename(list.dirs("./outputs/1_binary_classifier/", 
                                recursive = FALSE, 
                                full.names = TRUE)
  )

  for (folder in folders){
    performance_data <- read.csv(
                                 paste0(
                                        "./outputs/1_binary_classifier/", 
                                        folder ,"/classifier_performance.csv")
    )

    points(x = 1 - performance_data$False_Positive_Rate,
           y = performance_data$True_Positive_Rate)

    text(
         x = 1 - performance_data$False_Positive_Rate,
         y = performance_data$True_Positive_Rate,
         labels = folder,
         pos = 4,
         cex = 0.75
    )
  }

  legend("bottomright",
         legend = c(sprintf("Left-Left (AUC = %.3f)",  auc_table$AUC[1]),
                    sprintf("Right-Left (AUC = %.3f)", auc_table$AUC[2])),
         col = c("#1f77b4", "#d62728"), lty = c(1, 2), lwd = 2)

  dev.off()

  write.csv(auc_table, paste0(filepath, "/auc.csv"), row.names = FALSE)

}



calculate_methods <- function(y_true, y_pred){
  # Create the confusion matrix of this data.
  confusion_mat <- table(
                         Actual = factor(y_true, levels = c(1, 0)),
                         Predicted = factor(y_pred, levels = c(1, 0))
  )


  # Extract values from table
  TP <- as.numeric(confusion_mat[1])
  FP <- as.numeric(confusion_mat[2])
  FN <- as.numeric(confusion_mat[3])
  TN <- as.numeric(confusion_mat[4])
  P <- TP + FN
  N <- FP + TN

  Precision <- (TP) / (TP + FP) 
  Recall <- (TP) / (TP + FN) 

  return(list(
              # Aim to minimise
              MSE = ((FP + FN) / (P + N)),

              # Aim to maximise the following
              Sensitivity = (TP / P), 
              Specificity = (TN / N),
              Precision = (TP) / (TP + FP), # Reliability of positive predictions.
              MCC = (TP * TN - FP * FN) / sqrt((TP + FP) * (TP + FN) * (TN + FP) * (TN + FN)),
              F1_score = 2*(Precision * Recall)/(Precision + Recall),
              Balanced_Accuracy = ((TP / P) + (TN/N))/2
  )
  )
}

best_threshold <- function(orientation){

  if (orientation == 'LL'){ 
    data <- read.csv("outputs/1_binary_classifier/left_left_similarities.csv")
  } else {
    data <- read.csv("outputs/1_binary_classifier/right_left_similarities.csv")
  }

  data <- data %>%
    dplyr::transmute(Similarity, Y_true)

  # Get the predicted y values for all thresholds.
  for (thresh in seq(from = 0, to = 1, by = 0.001)){
    data[as.character(thresh)] <- as.integer(data$Similarity > thresh)
  }

  thresh_values <- colnames(data)[-c(1, 2)]

  results <- data.frame(
    Threshold = numeric(),
    Stats = numeric()
  )

  for (thresh_value in thresh_values){
    threshold_stats <- calculate_methods(
      y_true = data$Y_true,
      y_pred = data[, thresh_value]
    )

    results <- rbind(
      results,
      data.frame(
        Threshold = as.numeric(thresh_value),
        Stats = threshold_stats
      )
    )
  }

  # Extract the best threshold for each metric.
  best_results <- data.frame(
    Metric = c(
      "MSE",
      "Sensitivity",
      "Specificity",
      "Precision",
      "MCC",
      "F1_score",
      "Balanced_Accuracy"
    ),
    Threshold = c(
      results$Threshold[which.min(results$Stats.MSE)],
      results$Threshold[which.max(results$Stats.Sensitivity)],
      results$Threshold[which.max(results$Stats.Specificity)],
      results$Threshold[which.max(results$Stats.Precision)],
      results$Threshold[which.max(results$Stats.MCC)],
      results$Threshold[which.max(results$Stats.F1_score)],
      results$Threshold[which.max(results$Stats.Balanced_Accuracy)]
    ),
    Value = c(
      min(results$Stats.MSE),
      max(results$Stats.Sensitivity),
      max(results$Stats.Specificity),
      max(results$Stats.Precision),
      max(results$Stats.MCC),
      max(results$Stats.F1_score),
      max(results$Stats.Balanced_Accuracy)
    )
  )

  # Save results to CSV.
  output_file <- paste0(
    "outputs/2_roc_auc/best_thresholds_",
    orientation,
    ".csv"
  )

  write.csv(
    best_results,
    output_file,
    row.names = FALSE
  )

  print(best_results)

}

roc_auc()
best_threshold('LL')
best_threshold('RL')


