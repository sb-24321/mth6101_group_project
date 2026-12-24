# Who did what

## code/

| File | Author| Description | Outputs |
|:--|:--|:--|:--|
| 0_load_data.R | Sami | When sourced, loads all the datasets into a file | NA |

## code/1_binary_classifiers

| File | Author| Description | Outputs |
| :--|:--|:--| :--|
| 0_main.R | Sami | Integrates all sub-tasks performed this week into a singular function. | NA |
| 1_binary_classifier.R | Malaika | Performs binary classification on the 'features' dataset based on a given threshold for the left-left and right-left pairs of images. | outputs/1_binary_classifier_outputs/*/data.csv |
| 2_confusion_matrix.R | Sami | Creates the confusion matrix and calculates various performance measures. | outputs/1_binary_classifier_outputs/*/{classifier_performance.csv, confusion_matrix.csv} |

## code/2_classifier_comparison

| File | Author(s) | Description | Outputs |
| :--|:--|:--| :--|
| 0_main.R | Ela, Sami | Integrates all main subtasks performed this week into a singular function | NA |
| 1_roc_auc.R | Ela | For the left-left and right-left datasets, create the ROC curves, calculates various statistics and creates a relevant plot. | outputs/2_classifier_comparison_outputs/*|
| 2_best_threshold.R | Sami | Estimates the threshold through different methods. | Console outputs, on what is the best threshold given a method type. |
| 3_k_fold_cross_val.R | Sami | Estimates the threshold using k fold cross validation. | outputs/2_classifier_comparison_outputs/ |

## outputs/3_OpenAI_Classifier

| File | Author(s) | Description |
| :--|:--|:--|
| answer_key.csv | Jake | Created the subset of photos that will be given to the LLM, ensured that proportions are maintained |
| classification_results.csv | Jake | The results from the LLM classifier |
| metrics.csv | Jake | The performance of the LLM classifier.

## code/4_llm_comparison

| File | Author(s) | Description | Outputs |
| :--|:--|:--| :--|
| 1_classify_sample.R | Sami | Took the findings from 'outputs/3_OpenAI_Classifer/classification_results.csv' and created a table containing the true Y values and the predicted Y values for the LLM classifier as well as our own  | outputs/4_classifier_comparison/comparions.csv |
| 2_classifier_metrics.R | Sami | Created the statistics from the findings in `1_classify_sample.R`  | outputs/4_classifier_comparison/compare_performance.csv |

## code/5_clustering
| File | Author(s) | Description | Outputs |
| :--|:--|:--| :--|
| task_5.R | Misaki | Creates a distance matrix, plots the dendrogram and applies appropriate cuts to obtain clusters | Console outputs |

## code/APPENDIX_CODE
| File | Author(s) | Description | Outputs |
| :--|:--|:--| :--|
| appendix_code.R | Sami | Culminated all code into one file that reproduces all results into new `outputs` folder | code/APPENDIX_CODE/outputs |
