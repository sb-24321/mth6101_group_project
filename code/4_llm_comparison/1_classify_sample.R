#' Now what we have the LLM classifier, we need to compare it with the binary classifiers 
#' that we have made. Thus, using the same sample set as was used with the LLM classifier,
#' we will test to see how well our binary classifier does.


source("code/0_load_data.R") # for the features dataset
library(lsa) # for the `cosine` function

THRESHOLDS <- c(0.111, 0.304) # 0.111 => threshold from Youdens index, 0.304 => from MCC.

# Get the results from the LLM classifier.
llm_results <- read.csv("outputs/3_OpenAI_Classifier/classification_results.csv")

llm_result <- llm_results[1,]


# Get the pair of turtles
turtle_pair <- rbind(subset(features, path == llm_result$image_A), subset(features, path == llm_result$image_B))
# Calculate the cosine similarity
features_matrix <- turtle_pair[-c(1:4)]
similarity <- lsa::cosine(as.numeric(features_matrix[1,]), 
                  as.numeric(features_matrix[2,]))

# Create the results table for the subset.
results_table <- data.frame(
                            pair_id = character(),
                            similarity = numeric(),
                            true_y = numeric(),
                            llm_predicted = integer(),
                            youden_predicted = integer(),
                            f1_mcc_predicted = integer()
)

# Write in the predicted values from each classifier involved.

results_table <- rbind(results_table, data.frame())



# lsa::cosine(features_1, features_2)


