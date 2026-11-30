
library(dplyr)

treatment_summary <- function(data) {
  
  data %>%
    group_by(TRTMT) %>%
    summarise(
      n_patients = n(),
      mean_age = round(mean(AGE, na.rm = TRUE), 1),
      mean_bmi = round(mean(BMI, na.rm = TRUE), 1),
      mean_sysbp = round(mean(SYSBP, na.rm = TRUE), 1),
      deaths = sum(as.character(DEATH) == "1", na.rm = TRUE),
      mortality_rate = round((deaths / n_patients) * 100, 1),
      .groups = "drop"
    ) %>%
    mutate(
      treatment_group = ifelse(TRTMT == 0, "Placebo", "Digoxin")
    ) %>%
    select(treatment_group, everything(), -TRTMT)
}

