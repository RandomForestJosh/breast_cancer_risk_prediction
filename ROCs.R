
library(pROC)


get_AUCs <- function(df) {
  
  ROC_model_one <- roc(df$ground_truth, df$prediction_score, quiet = TRUE)
  ROC_model_two <- roc(df$ground_truth, df$prediction_score, quiet = TRUE)
  ROC_model_three <- roc(df$ground_truth, df$prediction_score, quiet = TRUE)
  ROC_model_four <- roc(df$ground_truth, df$prediction_score, quiet = TRUE)
}


compare_AUCs <- function(df) {
  
  # Set up ROC models
  ROC_model_one <- roc(df$ground_truth, df$prediction_score)
  ROC_model_two <- roc(df$ground_truth, df$prediction_score)
  ROC_model_three <- roc(df$ground_truth, df$prediction_score)
  ROC_model_four <- roc(df$ground_truth, df$prediction_score)
  
  # Structures to hold results
  rocs <- list(ROC_model_one, ROC_model_two, ROC_model_three, ROC_model_four)
  names(rocs) <- c("DL-1", "DL-2", "DL-3", "DL-4")
  num_models <- length(rocs)
  raw_p_values <- c()
  comparison_names <- c()
  
  # Get results
  for (i in 1:(num_models - 1)) {
    for (j in (i + 1):num_models) {
      test_result <- roc.test(rocs[[i]], rocs[[j]], method = "delong", boot.n = 10000)
      raw_p_values <- c(raw_p_values, test_result$p.value)
      comparison_names <- c(comparison_names, paste0(names(rocs)[i], " versus ", names(rocs)[j]))
    }
  }
  
  # Adjust for multiple comparisons
  adjusted_p_values <- p.adjust(raw_p_values, method = "holm")
  formatted_raw_p <- sapply(raw_p_values, format_p_value)
  formatted_adj_p <- sapply(adjusted_p_values, format_p_value)
  
  # Compile results
  pairwise_results <- data.frame(comparison = comparison_names, raw_p = formatted_raw_p, adjusted_p = formatted_adj_p)
  
  return(pairwise_results)
}
