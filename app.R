# Loading the packages and adding filters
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
      # This is where the plot will go
    )
  )
)

server <- function(input, output) {
  
}

shinyApp(ui, server)