#' From 1_classifier_samples, we created a table which compared the true value to the values
#' given by the LLM classifier and our own classifiers with different thresholds. Now, we
#' want to judge how effectively each classifier performs.

filepath <- "./outputs/4_classifier_comparison/"
filename <- "comparisons.csv"

classifiers_results <- read.csv(paste0(filepath, filename))

#' TODO: Create the confusion matrix based on this dataset.
