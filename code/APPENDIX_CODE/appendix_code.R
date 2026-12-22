#' This is the complete code in a single file. It should work and store everything within
#' this directory. In other words it should be self contained.


##########################################################################################
# 0 Load dataset and required packages 
##########################################################################################

features <- read.csv('ZakynthosTurtles_MegaDescriptor_features.csv') 

library(lsa)   # Contains the cosine function, calculates the cosine similarity.
library(dplyr) # Table manipulation. 
library(pROC)  # Used for creating the ROC curve.

library(cluster) # Used to clustering
library(mclust) # ^

##########################################################################################
# 1. Binary Classifier 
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

classify <- function(data, threshold, threshold_identifier){
  data$Y_pred <- ifelse(data$Similarity > threshold, 1, 0)
  data$Y_true <- ifelse(data$Turtle_1 == data$Turtle_2, 1, 0)
  classified <- data[, c("Y_true", "Y_pred")]

  # Save the results to a CSV file
  filepath <- paste0("outputs/1_binary_classifier/", 
                     threshold_identifier,
                     "_", data$Orientation_1[1], 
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

##########################################################################################
# 2. Classifer Comparison and Optimising Threshold 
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
}

##########################################################################################
# 3. OpenAI Classifier Results
##########################################################################################
# > Table of results from LLM classification

llm_results <- data.frame(
  right = c(89, 9, 39, 25, 104, 63, 45, 124, 19, 154,
            63, 157, 104, 160, 104, 49, 2, 39, 57, 137),

  left = c(58, 159, 106, 28, 85, 61, 107, 90, 133, 61,
           51, 31, 158, 158, 102, 138, 37, 94, 147, 30),

  Y_true = c(0, 0, 0, 1, 0, 1, 0, 0, 0, 0,
             0, 0, 0, 1, 1, 0, 0, 0, 0, 0),

  pair_id = sprintf("pair_%02d", 1:20),

  image_A = c(
    "images/rightIMG_4400.JPG",
    "images/rightIMG_3731.JPG",
    "images/rightIMG_7873.JPG",
    "images/rightIMG_2776.JPG",
    "images/rightIMG_6652.JPG",
    "images/rightIMG_3009.JPG",
    "images/rightIMG_2355.JPG",
    "images/rightIMG_0755.jpeg",
    "images/rightIMG_1446.JPG",
    "images/rightIMG_2500.JPG",
    "images/rightIMG_3009.JPG",
    "images/rightIMG_1482.JPG",
    "images/rightIMG_6652.JPG",
    "images/rightIMG_1965.jpg",
    "images/rightIMG_6652.JPG",
    "images/rightIMG_8005.JPG",
    "images/rightIMG_0961.JPG",
    "images/rightIMG_7873.JPG",
    "images/rightIMG_7144.JPG",
    "images/rightIMG_9907itstherightone.JPG"
  ),

  image_B = c(
    "images/leftIMG_7150.JPG",
    "images/leftIMG_1915.jpg",
    "images/leftIMG_0597.jpg",
    "images/leftIMG_7373.JPG",
    "images/leftIMG_3002.JPG",
    "images/leftIMG_7474.JPG",
    "images/leftIMG_0344.jpg",
    "images/leftIMG_4395.JPG",
    "images/leftIMG_8921.jpeg",
    "images/leftIMG_7474.JPG",
    "images/leftIMG_0916.jpeg",
    "images/leftIMG_1566.JPG",
    "images/leftIMG_1269.JPG",
    "images/leftIMG_1269.JPG",
    "images/leftIMG_1894.jpeg",
    "images/leftIMG_9895itsthebottomone.JPG",
    "images/leftIMG_7201.JPG",
    "images/leftIMG_2833.JPG",
    "images/leftIMG_4441.JPG",
    "images/leftIMG_0860.jpeg"
  ),

  Y_pred = c(1, 1, 1, 1, 1, 1, 1, 0, 0, 1,
             0, 1, 0, 1, 1, 0, 1, 1, 1, 1),

  stringsAsFactors = FALSE
)

##########################################################################################
# 4. LLM Classifier Comparison
##########################################################################################
# > Compare the results from the LLM classifier to the binary classifiers, using both
#   thresholds.

classifier_comparisons <- function(){
  # 0.111 => threshold from Youdens index, 0.304 => from MCC.
  THRESHOLDS <- c(0.111, 0.304)

  # Get the results from the LLM classifier.

  # Create the results table for the subset.
  results_table <- data.frame(
                              pair_id = character(),
                              similarity = numeric(),
                              true_y = numeric(),
                              llm_predicted = integer(),
                              youden_predicted = integer(),
                              f1_mcc_predicted = integer()
  )

  for (pair in c(1:20)){
    llm_result <- llm_results[pair,]

    # Get the pair of turtles
    turtle_pair <- rbind(
                         subset(features, path == llm_result$image_A), 
                         subset(features, path == llm_result$image_B))
    # Calculate the cosine similarity
    features_matrix <- turtle_pair[-c(1:4)]
    cos_sim <- lsa::cosine(as.numeric(features_matrix[1,]), 
                           as.numeric(features_matrix[2,]))

    # Write in the predicted values from each classifier involved.
    results_table <- rbind(results_table, data.frame(
                                                     pair_id = llm_result$pair_id,
                                                     similarity = cos_sim,
                                                     true_y = llm_result$Y_true,
                                                     llm_predicted = llm_result$Y_pred,
                                                     youden_predicted = ifelse(
                                                                               cos_sim > 0.111
                                                                               , 1, 0),
                                                     f1_mcc_predicted = ifelse(cos_sim > 0.304
                                                                               , 1, 0)
                                                     ))

  }

  # Save the results to a CSV file
  filepath <- "./outputs/4_classifier_comparison/"
  filename <- "comparisons.csv"

  dir.create(filepath, showWarnings = FALSE, recursive = TRUE)

  write.csv(
            results_table,
            paste0(filepath, filename),
            row.names = FALSE
  )

  #' Compare the classifiers.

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
  write.csv(comparison_table, paste0(filepath, filename), row.names = FALSE)

}



##########################################################################################
# 5. Clustering
##########################################################################################

clustering <- function() {

  # Create output folder
  filepath <- "./outputs/5_clustering/"
  
  dir.create(
    filepath,
    showWarnings = FALSE,
    recursive = TRUE
  )

  # Select only right-side photographs
  right_features <- subset(features, orientation == "right")

  # Select the 1,536 feature columns
  feature_cols <- grep(
    "^feature_[0-9]+$",
    names(right_features),
    value = TRUE
  )

  # Convert features into numerical matrix
  X_right <- as.matrix(right_features[, feature_cols])

  # Calculate vector lengths
  vector_lengths <- sqrt(rowSums(X_right^2))

  if (any(vector_lengths == 0)) {
    stop("Zero-length feature vectors detected.")
  }

  # Normalise feature vectors
  X_normalised <- X_right / vector_lengths

  # Calculate cosine similarities
  similarity_matrix <- X_normalised %*% t(X_normalised)

  # Calculate cosine distances
  distance_matrix <- 1 - similarity_matrix

  # Set diagonal to zero
  diag(distance_matrix) <- 0

  # Remove negative rounding errors
  distance_matrix[distance_matrix < 0] <- 0

  # Convert into distance object
  cosine_dist <- as.dist(distance_matrix)

  # Hierarchical clustering
  A <- agnes(
    x = cosine_dist,
    diss = TRUE,
    method = "average"
  )

  hc_average <- as.hclust(A)

  # Dendrogram with 40 clusters

  clusters_40 <- cutree(hc_average, k = 40)

  right_features$cluster <- clusters_40

  # Save photograph assignments
  write.csv(
    right_features,
    file.path(filepath, "right_features_with_clusters.csv"),
    row.names = FALSE
  )

  # Cluster comparison
  comparison <- table(
    Actual_Identity = right_features$identity,
    Cluster = right_features$cluster
  )

  write.csv(
    as.data.frame.matrix(comparison),
    file.path(filepath, "cluster_comparison_40.csv")
  )

  # Cluster purity
  cluster_purity <- sum(apply(comparison, 2, max)) /
    sum(comparison)

  # Adjusted Rand Index
  adjusted_rand_index <- adjustedRandIndex(
    right_features$identity,
    right_features$cluster
  )

  # Save dendrogram with 40 clusters
  png(
    file.path(filepath, "dendrogram_40.png"),
    width = 1600,
    height = 1000,
    res = 150
  )

  plot(
    A,
    which.plot = 2,
    main = "Hierarchical Clustering of Right-Side Turtle Images",
    xlab = "Photographs",
    ylab = "Cosine Distance",
    sub = "",
    cex = 0.6
  )

  rect.hclust(hc_average, k = 40, border = 2:6)

  dev.off()

  # Compare different numbers of clusters

  metrics <- data.frame()

  for (k in c(20, 30, 40, 50, 60)) {

    clusters <- cutree(hc_average, k = k)

    purity_table <- table(
      Actual = right_features$identity,
      Cluster = clusters
    )

    purity <- sum(apply(purity_table, 2, max)) /
      length(clusters)

    ari <- adjustedRandIndex(
      right_features$identity,
      clusters
    )

    metrics <- rbind(
      metrics,
      data.frame(
        Number_of_Clusters = k,
        Purity = purity,
        Adjusted_Rand_Index = ari
      )
    )

  }

  write.csv(
    metrics,
    file.path(filepath, "cluster_metrics.csv"),
    row.names = FALSE
  )

  # Check whether turtle photographs are together

  identity_check <- aggregate(
    cluster ~ identity,
    data = right_features,
    FUN = function(x) length(unique(x))
  )

  names(identity_check)[2] <- "Number_of_Clusters"

  write.csv(
    identity_check,
    file.path(filepath, "identity_check.csv"),
    row.names = FALSE
  )

  correctly_grouped <- sum(
    identity_check$Number_of_Clusters == 1
  )

  separated <- sum(
    identity_check$Number_of_Clusters > 1
  )


  # Full dendrogram with distance threshold 0.5

  png(
    file.path(filepath, "dendrogram_full.png"),
    width = 1600,
    height = 1000,
    res = 150
  )

  plot(
    hc_average,
    labels = FALSE,
    main = "Hierarchical Clustering of Right-Side Turtle Images",
    xlab = "Photographs",
    ylab = "Cosine Distance",
    sub = "",
    hang = -1
  )

  abline(
    h = 0.5,
    col = "red",
    lty = 2,
    lwd = 2
  )

  dev.off()

  # Cut dendrogram at distance 0.5
  clusters_05 <- cutree(hc_average, h = 0.5)

  # Add assignments to data
  right_features$cluster_05 <- clusters_05

  # Save assignments
  write.csv(
    right_features,
    file.path(filepath, "clusters_at_distance_05.csv"),
    row.names = FALSE
  )

  # Cluster sizes
  cluster_sizes <- table(clusters_05)

  cluster_size_data <- data.frame(
    Cluster = as.integer(names(cluster_sizes)),
    Photographs = as.integer(cluster_sizes)
  )

  write.csv(
    cluster_size_data,
    file.path(filepath, "cluster_sizes_05.csv"),
    row.names = FALSE
  )

  # Save cluster size plot
  png(
    file.path(filepath, "cluster_sizes_05.png"),
    width = 1400,
    height = 900,
    res = 150
  )

  barplot(
    cluster_sizes,
    main = "Number of Photographs in Each Cluster",
    xlab = "Cluster",
    ylab = "Number of Photographs",
    col = "steelblue",
    las = 2
  )

  dev.off()

  # Evaluate clustering at distance 0.5

  comparison_05 <- table(
    Actual_Identity = right_features$identity,
    Cluster = clusters_05
  )

  write.csv(
    as.data.frame.matrix(comparison_05),
    file.path(filepath, "cluster_comparison_05.csv")
  )

  purity_05 <- sum(apply(comparison_05, 2, max)) /
    sum(comparison_05)

  ari_05 <- adjustedRandIndex(
    right_features$identity,
    clusters_05
  )

  # Find clusters containing exactly two photographs

  double_clusters <- as.numeric(
    names(cluster_sizes[cluster_sizes == 2])
  )

  paired_clusters <- data.frame()

  for (cl in double_clusters) {

    photographs <- right_features[
      clusters_05 == cl,
      c("identity", "date", "cluster_05")
    ]

    photographs$Cluster <- cl

    paired_clusters <- rbind(
      paired_clusters,
      photographs
    )
  }

  write.csv(
    paired_clusters,
    file.path(filepath, "paired_clusters_05.csv"),
    row.names = FALSE
  )

  # Pair precision and recall

  pair_correct <- sapply(double_clusters, function(cl) {

    identities <- right_features$identity[
      clusters_05 == cl
    ]

    length(unique(identities)) == 1
  })

  correct_pairs <- sum(pair_correct)

  incorrect_pairs <- sum(!pair_correct)

  total_same_turtle_pairs <- length(
    unique(right_features$identity)
  )

  pair_precision <- if (
    correct_pairs + incorrect_pairs > 0
  ) {
    correct_pairs / (correct_pairs + incorrect_pairs)
  } else {
    NA_real_
  }

  pair_recall <- correct_pairs /
    total_same_turtle_pairs

  # Save pair evaluation results
  pair_evaluation <- data.frame(
    Correctly_Grouped_Pairs = correct_pairs,
    Incorrectly_Grouped_Pairs = incorrect_pairs,
    Total_Genuine_Pairs = total_same_turtle_pairs,
    Pair_Precision = pair_precision,
    Pair_Recall = pair_recall
  )

  write.csv(
    pair_evaluation,
    file.path(filepath, "pair_evaluation.csv"),
    row.names = FALSE
  )

  # Save final summary

  final_summary <- data.frame(
    Number_of_Photographs = nrow(right_features),
    Number_of_Identities = length(unique(right_features$identity)),
    Clusters_40_Purity = cluster_purity,
    Clusters_40_ARI = adjusted_rand_index,
    Number_of_Clusters_05 = length(unique(clusters_05)),
    Clusters_05_Purity = purity_05,
    Clusters_05_ARI = ari_05,
    Correctly_Grouped_Turtles = correctly_grouped,
    Separated_Turtles = separated,
    Correctly_Grouped_Pairs = correct_pairs,
    Incorrectly_Grouped_Pairs = incorrect_pairs,
    Pair_Precision = pair_precision,
    Pair_Recall = pair_recall
  )

  write.csv(
    final_summary,
    file.path(filepath, "final_summary.csv"),
    row.names = FALSE
  )

}


main <- function(){
  # TASK 1
  similarities("left", "left")
  similarities("right", "left")

  # Using the similarity values, we can now test against different thresholds. 
  LL_sim <- read.csv("outputs/1_binary_classifier/left_left_similarities.csv")
  RL_sim <- read.csv("outputs/1_binary_classifier/right_left_similarities.csv")
  
  # Basic threshold
  classify(data = LL_sim, threshold = 0.5, threshold_identifier = "default")
  classify(data = RL_sim, threshold = 0.5, threshold_identifier = "default")
  
  # Thresholds calculated from Youdens J Statistic.
  classify(data = LL_sim, threshold = 0.0837, threshold_identifier = "Youden")
  classify(data = RL_sim, threshold = 0.111, threshold_identifier = "Youden")
  
  # Thresholds calculated from maximising MCC
  classify(data = LL_sim, threshold = 0.315, threshold_identifier = "MCC")
  classify(data = RL_sim, threshold = 0.304, threshold_identifier = "MCC")

  # TASK 2
  roc_auc()
  best_threshold('LL')
  best_threshold('RL')

  # TASK 4
  classifier_comparisons()

  # TASK 5
  clustering()
}

main()
