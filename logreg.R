
library(tidyverse)


logreg_for_predictions_at_threshold <- function(df){

  # df should contain:
  
  # TP_prediction       = TP: 1, or FN: 2, for the algorithm being evaluated
  # final_interval      = time to event in days
  # AgeAtScreening      = in years
  # Grade_for_analysis  = 1, 2, 3
  # Density             = dense: 1 (BI-RADS density c or d), or not-dense: 0 (BI-RADS density a or b)
  # Molecular_subtype   = Luminal A (ER+/PR+/HR2-), Luminal B (ER+/PR-/HR2-), Luminal B (ER+/PR+/-/HR2+), HER2 positive (ER-/PR-/HR2+), or Triple negative (ER-/PR-/HR2-)
  
  model <- glm(
    TP_prediction ~
      final_interval +
      AgeAtScreening +
      Grade_for_analysis +
      Density +
      Molecular_subtype,
    family = binomial(link = "logit"),
    data = df
  )
  
  return(list(summary = summary(logreg_model), coefficients = tidy(logreg_model, exponentiate = TRUE, conf.int = TRUE)))
}
