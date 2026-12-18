#' This is the complete code in a single file. It should work and store everything within
#' this directory. In other words it should be self contained.


##########################################################################################
# 0 Load dataset and required packages 
##########################################################################################

features <- read.csv('ZakynthosTurtles_MegaDescriptor_features.csv') 

library(lsa)   # Contains the cosine function, calculates the cosine similarity.
library(dplyr) # Table manipulation. 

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
    Similarity = numeric()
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

        # Determine the actual label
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
          Similarity = similarity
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

cat("\n\nStarted calculating similarities\n")
#similarities("left", "left")
#similarities("right", "left")
cat("Finished calculating similarities\n\n")

#' Using the similarity values, we can now test against different thresholds. 
LL_sim <- read.csv("outputs/1_binary_classifier/left_left_similarities.csv")
RL_sim <- read.csv("outputs/1_binary_classifier/right_left_similarities.csv")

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

cat("Testing a default threshold of 0.5\n")
classify(data = LL_sim, threshold = 0.5)
classify(data = RL_sim, threshold = 0.5)
cat("Tested a default threshold of 0.5\n\n")

