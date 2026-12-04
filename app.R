# Loading the packages and adding filters. Add in the scatter plot. Now adding in a table. Integrating shinydashboard. Add information section.
# Now integrating the survival package.
library(shiny)
library(shinydashboard)
library(tidyverse)
library(survival)
# Loading in the data using load_dig()
source("R/data_prep.R")
dig <- load_dig()

ui <- dashboardPage(
  dashboardHeader(title = "DIG Trial Explorer"),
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
       #Baseline tab
         tabPanel("Baseline",
                 p("This tab uses all patients in the trial so the sidebar filters do not apply here."),
                    #Compares the patients before treatment to check for randomisation
                 #Uses full data
          
                 fluidRow(
                      box(width = 12, title = "Baseline Characteristics by Treatment Group",
                          status = "warning", solidHeader = TRUE,
                          tableOutput("baseline_table")),
                      box(width = 12, title = "Distribution by treatment group",
                          status = "warning", solidHeader = TRUE,
                          selectInput("hist_var", "Choose variable:",
                                      choices = c("Age" = "AGE", "Ejection fraction (%)" = "EJF_PER", "BMI" = "BMI")),
                          plotOutput("baseline_hist")))),
                    
                #Outcomes tab    
        tabPanel("Outcomes",
                 p("Outcomes use all patients in the trial, so the sidebar filters do not apply here."),
                 #Shows what happens after treatment
                 #bar chart of outcomes per group
                 fluidRow(
                   valueBoxOutput("vb_placebo", width = 6),
                   valueBoxOutput("vb_digoxin", width = 6)),
                 fluidRow(
                   box(width = 12, title = "Outcome rates by treatment group",
                       status = "warning", solidHeader = TRUE,
                       plotOutput("outcomes_plot")))),
                 
                 
                 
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
                              downloadButton("download_data", "Download CSV"),
                              dataTableOutput("table1"))))
     )
   )
 )
    
)

server <- function(input, output) {
  dig_sub <- reactive({
    dig %>%
      filter(TRTMT == input$treatment) %>%
      filter(SEX == input$sex) %>%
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
  }, options = list(scrollX = TRUE, pagelength = 10))
  
  output$download_data <- downloadHandler(
    filename = function() "dig_filtered.csv",
    content = function(file) write.csv(dig_sub(), file, row.names = FALSE)
  )
  
  
  surv_data <- reactive({
    dig %>%
      filter(SEX == input$sex) %>%
      filter(AGE >= input$age[1] & AGE <= input$age[2])
  })
  
  # Kaplan-Meier curve for placebo vs digoxin
  output$km_plot <- renderPlot({
    fit <- survfit(Surv(DEATHDAY, death_event) ~ TRTMT, data = surv_data())
    plot(fit, col = c("blue", "red"), lwd = 2,
         xlab = "Days since randomisation",
         ylab = "Probability of survival",
         main = "Kaplan-Meier survival by treatment group")
    legend("bottomleft", legend = c("Placebo", "Digoxin"),
           col = c("blue", "red"), lwd = 2)
  })
  
  #Baseline table
  output$baseline_table <- renderTable({
    dig %>%
      group_by(TRTMT) %>%
      summarise(N = n(),
                'Mean age' = round(mean(AGE, na.rm = TRUE), 1),
                                   `% female` = round(100 * mean(SEX == "Female", na.rm = TRUE), 1),
                                   `Mean EF (%)` = round(mean(EJF_PER, na.rm = TRUE), 1),
                                   `Mean BMI` = round(mean(BMI, na.rm = TRUE), 1),
                                   `% NYHA III/IV` = round(100 * mean(FUNCTCLS %in% c("NYHA III", "NYHA IV")), 1),
                                   `% diabetic` = round(100 * mean(DIABETES == "Yes", na.rm = TRUE), 1)) %>%
                                     rename(Treatment = TRTMT)
    }, digits = 1)
                                  

#Baseline histogram per chosen variable (Age, EF or BMI) and per treatment
  output$baseline_hist <- renderPlot({
    ggplot(dig, aes(x = .data[[input$hist_var]], fill = TRTMT)) +
      geom_histogram(alpha = 0.5, position = "identity", bins = 30) +
      scale_fill_manual(values = c(Placebo = "blue", Digoxin = "red")) +
      labs(x = input$hist_var, y = "Count", fill = "Treatment")
    #Alpha 0.5 makes bars see through so we can see overlap as purple
    #Position = identity draws the graphs on top of each other
    #Learnt this method from https://ggplot2.tidyverse.org/reference/geom_histogram.html
  })
#Outcome rates
  #mean = proportion
  outcome_rates <- dig %>%
    group_by(TRTMT) %>%
    summarise(`Death` = 100 * mean(death_event),
              `Death or hopsitalisation for worsening HF` = 100 * mean(DWHF)) %>%
    pivot_longer(-TRTMT, names_to = "Outcome", values_to = "Percent")
  
  output$vb_placebo <- renderValueBox({
    rate <- outcome_rates %>% filter(TRTMT == "Placebo",
                                     Outcome == "Death") %>% pull(Percent)
    valueBox(paste0(round(rate, 1), "%"), "Died: Placebo",
             icon = icon("heart"), color = "blue")
    #Value boxes: death rate in each group
    # Icons were found on shinydashboard's guide
    #Specific icons were found on website below
    #https://fontawesome.com/search?ic=free
  })
  output$vb_digoxin <- renderValueBox({
    rate <- outcome_rates %>% filter(TRTMT == "Digoxin",
                                     Outcome == "Death") %>% pull(Percent)
    valueBox(paste0(round(rate, 1), "%"), "Died: Digoxin", 
             icon = icon("pills"), color = "red")
  })
  #Side by side bars comparing the groups
  output$outcomes_plot <- renderPlot({
    ggplot(outcome_rates, aes(x = Outcome, y = Percent, fill = TRTMT)) +
      geom_col(position = "dodge") +
      geom_text(aes(label = paste0(round(Percent, 1), "%")),
                    position = position_dodge(width = 0.9),
                vjust = -0.4) +
      scale_fill_manual(values = c(Placebo = "blue", Digoxin = "red")) +
      labs(x = NULL, y = "% of patients", fill = "Treatment")
  })
}

shinyApp(ui = ui, server = server)