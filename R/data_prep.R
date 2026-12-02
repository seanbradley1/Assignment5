library(dplyr)
library(readr)

load_dig <- function(path = "data/DIG.csv") {
  read_csv(path, show_col_types = FALSE) %>%
    mutate(
      death_event = DEATH,
      TRTMT = factor(TRTMT, levels = c(0, 1), labels = c("Placebo", "Digoxin")),
      SEX = factor(SEX, levels = c(1, 2), labels = c("Male", "Female")),
      RACE = factor(RACE, levels = c(1, 2), labels = c("White", "Non-white")),
      DEATH = factor(DEATH, levels = c(0,1), labels = c("Alive", "Died")),
      FUNCTCLS = factor(FUNCTCLS, levels = 1:4, labels = c("NYHA I", "NYHA II", "NYHA III", "NYHA IV")),
      EJFMETH = factor(EJFMETH, levels = 1:3, labels = c("Radionuclide", "Angiography", "2D Echo")),
      CHFETIOL = factor(CHFETIOL, levels = 1:6, labels = c("Ischemic", "Hypertensive", "Valvular", "Idiopathic", "Alcohol related","Other")),
      REASON = factor(REASON, levels = 1:5,  labels = c("Worsening heart failure", "Other cardiac", "Other vascular", "Unknown", "Non-cardiac, non-vascular")),
      
      across(c(PREVMI, ANGINA, DIABETES, HYPERTEN, DIGUSE, DIURETK, DIURET,
               KSUPP, ACEINHIB, NITRATES, HYDRAL, VASOD),
             ~ factor(.x, levels = c(0, 1), labels = c("No", "Yes")))
    ) %>%
    mutate(
      KLEVEL = if_else(KLEVEL < 2 | KLEVEL > 10, NA_real_, KLEVEL)
    ) %>%
    
    mutate(
      AGE_GROUP = cut(AGE, breaks = c(-Inf, 49, 59, 69, 79, Inf),
                      labels = c("<50", "50-59", "60-69", "70-79", "80+")),
      EF_GROUP = cut(EJF_PER, breaks = c(-Inf, 24, 34, Inf),
                     labels = c("<25%", "25-34%", "35-45%")),
      BMI_GROUP = cut(BMI, breaks = c(-Inf, 18.5, 25, 30, Inf), right = FALSE,
                      labels = c("Underweight", "Normal", "Overweight", "Obese")),
      FOLLOWUP_MONTHS = DEATHDAY / 30.44
    )
  
}

