## Assignment5

Developing an interactive Shiny/Shinydashboard app using the DIG trial dataset.
The DIG (Digitalis Investigation Group) Trial is a randomised, double-blind trial of digoxin against placebo in 6,800 individuals with heart failure.

**Live App:** https://seanbradley1.shinyapps.io/dig-trial-app/

**Authors:** Niall Cassidy, Séan Bradley

## Layout of App

**Information:**
Information about the trial, taken from assignment 4.

**Baseline:**
Comparing baseline characteristics of the groups to see if randomisation was effective.

**Outcomes:**
Death rates and also rates of death or hospitalisation for worsening heart failure. Comparing placebo and digoxin group.

**Survival:**
Kaplan-Meier survival curves comparing both groups. Filters for age and sex.

**Relationships:**
Scatter plot of Age v BMI with a linear trend line and the correlation. Filters for placebo or digoxin, age and sex.

**Data Explorer:**
Table of the filtered patients. Button to download dataset as a CSV for convenience. 

## Filters
Sidebar filters (treatment group, sex, and age range) apply to the Relationships and Data Explorer tabs. The Survival always compares both treatment groups but can filter for age and sex. Baseline and Outcomes use all patients so no filters apply. 

## Run the app locally

Requires R (4.1 or newer) and RStudio

**1:** Clone the repository:
```
git clone https://github.com/seanbradley1/Assignment5.git
```

**2:** Open the project folder in RStudio.

**3:** Install the packages:
```
install.packages(c("shiny", "shinydashboard", "tidyverse", "survival"))
```
**4:** Run the app
```
shiny::runApp()
```

## Project Structure
```
app.R                   # The Shiny app: UI (tabs, filters) and server (plots, tables)
R/data_prep.R           # load_dig(): reads the data, labels coded variables, cleans values
scripts/clean_data.R    # Data cleaning script
data/DIG.csv            # The DIG Trial dataset
data/DIG_code_book.pdf  # Code book describing each variable
Assignment 5.Rproj      # RStudio project file
README.md
```
## Data

The DIG Trial dataset and code book were provided for this assignment. Coded variables were converted into labelled factors in R/data_prep.R. Clear data entry errors were dealt with.

## Deployment

App is deployed to shinyapps.io with the rsconnect package:
```
rsconnect::deployApp()
```

## Reference
The Digitalis Investigation Group. The effect of digoxin on mortality and morbidity in patients with heart failure. New England Journal of Medicine, 1997; 336:525–533.

