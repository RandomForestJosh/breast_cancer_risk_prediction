
library(dplyr)
library(tibble)


gain_chart_results <- function(df, prediction_score) {
  
  # Create empty tibble to store results
  results_df <- tibble(
    "top_percentage" = numeric(),
    
    "num_future_cancers" = numeric(), # All cancer types (ICs + NRCs + NRICs)
    "perc_future_cancers" = numeric(), # ...and as a percentage
    
    "num_ICs" = numeric(), 
    "perc_ICs" = numeric(), 
    
    "num_NRCs" = numeric(), 
    "perc_NRCs" = numeric(), 
    
    "num_NRICs" = numeric(), 
    "perc_NRICs" = numeric(), 
    
    "NumRecalled" = numeric(), 
    
    "RecallRate" = numeric(), 
    "score_type" = character(),
    
    "recalled_patients" = list() # Store recalled individuals for further investigation
  )
  
  percentage_interval <- 0.01 
  percentage_current <- percentage_interval
  percentage_finish <- 1 
  
  # Add 0 and 100% of cancers for 0% and 100% recall
  results_df <- results_df %>% 
    add_row(top_percentage = 0, 
            num_future_cancers = 0,
            perc_future_cancers = 0,
            num_ICs = 0,
            perc_ICs = 0,
            num_NRCs = 0,
            perc_NRCs = 0,
            num_NRICs = 0,
            perc_NRICs = 0,
            NumRecalled = 0,
            score_type = prediction_score,
            recalled_patients = NA 
    )
  results_df <- results_df %>% 
    add_row(top_percentage = 1, 
            num_future_cancers = nrow(df %>% filter(Cancer_type != "No cancer")),
            perc_future_cancers = 1,
            num_ICs = nrow(df %>% filter(Cancer_type == "Interval cancer")),
            perc_ICs = 1,
            num_NRCs = nrow(df %>% filter(Cancer_type == "Next round cancer")),
            perc_NRCs = 1,
            num_NRICs = nrow(df %>% filter(Cancer_type == "Next round interval cancer")),
            perc_NRICs = 1,
            NumRecalled = nrow(df),
            RecallRate = 1,
            score_type = prediction_score,
            recalled_patients = NA
    )
  
  # Loop through thresholds
  while (percentage_current < percentage_finish) {
    
    temp_copy <- df
    # Establish empty dataframe to hold invidiuals that would be recalled
    recalled_patients <- df %>% slice(0)
    
    found_future_cancers <- 0
    found_ICs <- 0
    found_NRCs <- 0
    found_NRICs <- 0
    
    # Find threshold corresponding to percentage recall
    top_percent <- as.numeric(quantile(df[[prediction_score]], probs = percentage_current))
    
    recalled_patients <-  bind_rows(recalled_patients, temp_copy %>% filter(get(prediction_score) >= top_percent))
    num_recalled <- nrow(recalled_patients)
    recall_rate <- (num_recalled/(nrow(temp_copy)))*100
    
    # Get counts
    found_future_cancers <- sum((recalled_patients %>% filter(Cancer_type != "No cancer"))$ground_truth)
    found_future_cancers_as_perc <- (found_future_cancers/nrow(temp_copy %>% filter(Cancer_type != "No cancer")))
    
    found_ICs <- sum((recalled_patients  %>% filter(Cancer_type == "Interval cancer"))$ground_truth)
    found_ICs_as_perc <- (found_ICs/nrow(temp_copy %>% filter(Cancer_type == "Interval cancer")))
    
    found_NRCs <- sum((recalled_patients  %>% filter(Cancer_type == "Next round cancer"))$ground_truth)
    found_NRs_as_perc <- (found_NRCs/nrow(temp_copy %>% filter(Cancer_type == "Next round cancer")))
    
    found_NRICs <- sum((recalled_patients  %>% filter(Cancer_type == "Next round interval cancer"))$ground_truth)
    found_NRICs_as_perc <- (found_NRICs/nrow(temp_copy %>% filter(Cancer_type == "Next round interval cancer")))
    
    # Update results dataframe
    results_df <- results_df %>% 
      add_row(top_percentage = (1-percentage_current), 
              
              num_future_cancers = found_future_cancers,
              perc_future_cancers = found_future_cancers_as_perc,
              num_ICs = found_ICs,
              perc_ICs = found_ICs_as_perc,
              num_NRCs = found_NRCs,
              perc_NRCs = found_NRs_as_perc,
              num_NRICs = found_NRICs,
              perc_NRICs = found_NRICs_as_perc,
              NumRecalled = num_recalled,
              RecallRate = recall_rate,
              score_type = prediction_score,
              recalled_patients = NA #list(recalled_patients$ExamID) # for further investigation
      )
    
    percentage_current <- percentage_current + percentage_interval
  }
  
  return(results_df)
}

}