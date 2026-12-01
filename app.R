# Loading the packages and adding filters. Add in the scatter plot.
library(shiny)
library(tidyverse)

dig <- read.csv("data/DIG.csv") %>%
  mutate(Treatment = factor(TRTMT, levels = c(0, 1), labels = c("Placebo", "Digoxin")),
         Sex = factor(SEX, levels = c(1, 2), labels = c("Male", "Female")))

ui <- fluidPage(
  titlePanel("DIG Trial Explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput(inputId = "treatment", label = "Choose Treatment Group:",
                  choices = c("Placebo", "Digoxin"), multiple = FALSE),
      radioButtons(inputId = "sex", label = "Choose Sex:",
                   choices = c("Male", "Female")),
      # The ages in the data range from 21 to 90.
      sliderInput("age", "Choose Age Range:", min = 21, max = 90, value = c(21, 90))
    ),
    mainPanel(
      plotOutput("plot1")
    )
  )
)

server <- function(input, output) {
  # Scatter plot of Age vs BMI.
  output$plot1 <- renderPlot({
    dig %>%
      filter(Treatment == input$treatment) %>%
      filter(Sex == input$sex) %>%
      filter(AGE >= input$age[1] & AGE <= input$age[2]) %>%
      ggplot(aes(x = AGE, y = BMI)) + 
      geom_point(alpha = 0.4) + 
      geom_smooth(method = "lm") + 
      labs(x = "Age (years)", y = "BMI", title = "Age vs BMI")
  })
}

shinyApp(ui, server)