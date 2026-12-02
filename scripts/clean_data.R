# 1. Layout
## Cleaning and tidying data as first step
## done by Niall Cassidy on 29/11/26

library(dplyr)
library(forcats)
library(readr)
library(naniar)

# 2. Loading Data
dig <- read_csv("data/DIG.csv")

head(dig)

summary(dig)

glimpse(dig)

miss_var_summary(dig)

# 6800 rows, 72 columns. Every column read as a number (dbl)

# Reason is 65% missing which is expected since only patients who have died have one

# KLEVEL is 12% missing, min = 0, max = 434. Both impossible so extreme values will be set to NA

# KSUPP is 10% missing

# TRTMT has a mean 0.4996 showing randomisation worked and both arms are nearly exactly equal.

colnames(dig)

# 3. Choosing Columns

# Deciding what variables to keep

# Decision for now is to just keep all 72 columns and select what we need for each section. If Séan has issue with this we can change later.

# ID kept as a unique patient identifier key

# 4. Recode into labelled factors

dig <- dig %>%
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
  )

table(dig$TRTMT)
table(dig$DEATH, dig$death_event)
table(dig$CHFETIOL, useNA = "ifany")


# 5. Impossible Values

sum(dig$KLEVEL < 2 | dig$KLEVEL > 10, na.rm = TRUE)

dig <- dig %>%
  mutate(KLEVEL = if_else(KLEVEL <2 | KLEVEL > 10, NA_real_, KLEVEL))

summary(dig$KLEVEL)

sum(dig$CHESTX < 0.3, na.rm = TRUE)

# 6. Derived variables

dig <- dig %>%
  mutate(
    AGE_GROUP = cut(AGE, breaks = c(-Inf, 49, 59, 69, 79, Inf),
                    labels = c("<50", "50-59", "60-69", "70-79", "80+")),
    EF_GROUP = cut(EJF_PER, breaks = c(-Inf, 24, 34, Inf),
                   labels = c("<25%", "25-34%", "35-45%")),
    BMI_GROUP = cut(BMI, breaks = c(-Inf, 18.5, 25, 30, Inf), right = FALSE,
                    labels = c("Underweight", "Normal", "Overweight", "Obese")),
    FOLLOWUP_MONTHS = DEATHDAY / 30.44
  )

table(dig$AGE_GROUP)
table(dig$EF_GROUP)
table(dig$BMI_GROUP, useNA = "ifany")
    

