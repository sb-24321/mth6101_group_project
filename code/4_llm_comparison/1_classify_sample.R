#' Now what we have the LLM classifier, we need to compare it with the binary classifiers 
#' that we have made. Thus, using the same sample set as was used with the LLM classifier,
#' we will test to see how well our binary classifier does.


source("code/0_load_data.R") # for the features dataset
library(lsa) # for the `cosine` function

# 0.111 => threshold from Youdens index, 0.304 => from MCC.
THRESHOLDS <- c(0.111, 0.304)

# Get the results from the LLM classifier.
llm_results <- read.csv("outputs/3_OpenAI_Classifier/classification_results.csv")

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
  turtle_pair <- rbind(subset(features, path == llm_result$image_A), subset(features, path == llm_result$image_B))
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
                                                   youden_predicted = ifelse(cos_sim > 0.111, 1, 0),
                                                   f1_mcc_predicted = ifelse(cos_sim > 0.304, 1, 0)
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

cat(paste0("Results saved in: ", filepath, filename, "\n"))





