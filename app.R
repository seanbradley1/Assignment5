# Loading the packages and adding filters. Add in the scatter plot. Now adding in a table. Integrating shinydashboard.
library(shiny)
library(shinydashboard)
library(tidyverse)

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

# Scatter Plot and Table - put them side by side.
  dashboardBody(
    fluidRow(
      box(width = 4, title = "Scatter Plot", collapsible = TRUE,
          status = "warning", solidHeader = TRUE,
          plotOutput("plot1")),
      box(width = 8, title = "Data", collapsible = TRUE,
          status = "warning", solidHeader = TRUE,
          dataTableOutput("table1"))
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
}

shinyApp(ui = ui, server = server)