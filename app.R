# Loading the packages and adding filters. Add in the scatter plot. Now adding in a table. Integrating shinydashboard. Add information section.
# Now integrating the survival package.
library(shiny)
library(shinydashboard)
library(tidyverse)
library(survival)

dig <- read.csv("data/DIG.csv") %>%
  mutate(Treatment = factor(TRTMT, levels = c(0, 1), labels = c("Placebo", "Digoxin")),
         Sex = factor(SEX, levels = c(1, 2), labels = c("Male", "Female")))

ui <- dashboardPage(
  dashboardHeader(title = "DIG Trial Explorer", titleWidth = 450),
# Sidebar with the filters  
  dashboardSidebar(
    selectInput(inputId = "treatment", label = "Choose Treatment Group:",
                choices = c("Placebo", "Digoxin"), multiple = FALSE),
    radioButtons(inputId = "sex", label = "Choose Sex:",
                 choices = c("Male", "Female")),
    # The ages in the data range from 21 to 90.
    sliderInput("age", "Choose Age Range:", min = 21, max = 90, value = c(21, 90))
  ),

# Tabs now included - one tab per section.
  dashboardBody(
    fluidRow(
      tabBox(width = 12, id = "tabs", 
        tabPanel("Information",
                 fluidRow(box(width = 12, title = "Information", collapsible = TRUE,
                              status = "warning", solidHeader = TRUE,
                              p("The Digitalis Investigation Group Trial was a randomized, double-blind, multicenter trial with more than 300 centers in the 
                              United States and Canada taking part. The purpose of the trial was to examine the safety and efficacy of Digoxin in 
                              treating patients with congestive heart failure in sinus rhythm. Digitalis was introduced more than 200 years ago and has 
                              since become a commonly prescribed medication for the treatment of heart failure; however, there was considerable 
                              uncertainty surrounding its safety and efficacy."),
                              p("The DIG dataset consists of baseline and outcome data from the main DIG trial. In the main trial, heart failure patients 
                              meeting the eligibility criterion and whose ejection fraction was 45% or less were randomized to receive either a placebo or 
                              digoxin. Outcomes assessed in the trial included: cardiovascular mortality, hospitalization or death from worsening heart 
                              failure, hospitalization due to other cardiovascular causes and hospitalization due to non-cardiovascular causes."),
                              p("Use the filters on the left to explore the data for the different treatment groups, sex and age ranges."),
                              p("Source: Assignment 4 Introduction.")))),
        tabPanel("Baseline",
                  p("Baseline Characteristics by Treatment Group:")),
        tabPanel("Outcomes",
                 p("Outcome Rates by Treatment Group:")),
        tabPanel("Survival",
                 fluidRow(box(width = 12, title = "Kaplan-Meier Survival by Treatment Group",
                              collapsible = TRUE, status = "warning", solidHeader = TRUE,
                              plotOutput("km_plot")))),
        tabPanel("Relationships",
                 fluidRow(box(width = 12, title = "Age vs BMI", collapsible = TRUE,
                              status = "warning", solidHeader = TRUE,
                              plotOutput("plot1")))),
        tabPanel("Data Explorer",
                 fluidRow(box(width = 12, title = "Filtered Data", collapsible = TRUE,
                              status = "warning", solidHeader = TRUE,
                              dataTableOutput("table1"))))
     )
   )
 )
    
)

server <- function(input, output) {
  dig_sub <- reactive({
    dig %>%
      filter(Treatment == input$treatment) %>%
      filter(Sex == input$sex) %>%
      filter(AGE >= input$age[1] & AGE <= input$age[2])
  })
  
  # Scatter plot of Age vs BMI using filtered data.
  output$plot1 <- renderPlot({
    ggplot(data = dig_sub(), aes(x = AGE, y = BMI)) +
      geom_point(alpha = 0.4) + 
      geom_smooth(method = "lm") + 
      labs(x = "Age (years)", y = "BMI", title = "Age vs BMI")
  })
  # Table of filtered data.
  output$table1 <- renderDataTable({
    dig_sub()
  })
  surv_data <- reactive({
    dig %>%
      filter(Sex == input$sex) %>%
      filter(AGE >= input$age[1] & AGE <= input$age[2])
  })
  
  # Kaplan-Meier curve for placebo vs digoxin
  output$km_plot <- renderPlot({
    fit <- survfit(Surv(DEATHDAY, DEATH) ~ Treatment, data = surv_data())
    plot(fit, col = c("blue", "red"), lwd = 2,
         xlab = "Days since randomisation",
         ylab = "Probability of survival",
         main = "Kaplan-Meier survival by treatment group")
    legend("bottomleft", legend = c("Placebo", "Digoxin"),
           col = c("blue", "red"), lwd = 2)
  })
}

shinyApp(ui = ui, server = server)