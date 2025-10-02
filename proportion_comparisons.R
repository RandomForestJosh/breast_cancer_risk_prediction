
library(tidyverse)
library(DescTools)


CochraneQTest <- function(df, df_IC_only, df_NRCs_only, df_NRICs_only){
  
  # Each df should contain:
  # Algorithm   = algorithm identifier
  # Prediction  = binary prediction for each case
  
  all_future_cancers <- (CochranQTest(Prediction ~ Algorithm | case, data = df))$p.value
  ICs_only <- (CochranQTest(Prediction ~ Algorithm | case, data = df_IC_only))$p.value
  NRCs_only <- (CochranQTest(Prediction ~ Algorithm | case, data = df_NRCs_only))$p.value
  NRICs_only <- (CochranQTest(Prediction ~ Algorithm | case, data = df_NRICs_only))$p.value
  
  message(
    "All future cancers\t=\t", all_future_cancers,
    "Interval cancers only\t=\t", ICs_only,
    "Next round cancers only\t=\t", NRCs_only,
    "Next round interval cancers only\t=\t", NRICs_only
  )
}


pairwise_mcnemar <- function(df) {
  
  # df should contain binary predictions for each algorithm, indicating correct: 1, or incorrect: 0
  
  algos <- colnames(df)
  comparisons <- combn(algos, 2, simplify = FALSE)
  
  results <- map_dfr(comparisons, function(pair) {
    tab <- table(df[[pair[1]]], df[[pair[2]]])
    test <- mcnemar.test(tab, correct = TRUE)
    
    tibble(
      algo1 = pair[1],
      algo2 = pair[2],
      statistic = test$statistic,
      p_value = test$p.value
    )
  }) %>% mutate(p_adj = p.adjust(p_value, method = "holm")) 
  
  return(results)
}

