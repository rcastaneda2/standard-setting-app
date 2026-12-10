library(shiny)
library(dplyr)
library(shinyjs)
library(DT)
library(shinyWidgets)


ui <- fluidPage(
  # 
  # # Include styles
  # tags$head(
  #   tags$link(
  #     rel = "stylesheet",
  #     type = "text/css",
  #     href = "styles.css"
  #   )
  # ),
  # 
  # # Toggle switch for dark mode
  # useShinyjs(),
  # toggleSwitch(
  #   inputId = "darkmode",
  #   label = "Dark mode",
  #   value = FALSE
  # ),
  
  # Input widgets for new rater name and scores
  textInput("new_rater", "Enter new rater name"),
  numericInput("score1", "Enter score for item 1", value = 0, min = 0, max = 1),
  numericInput("score2", "Enter score for item 2", value = 0, min = 0, max = 1),
  numericInput("score10", "Enter score for item 3", value = 0, min = 0, max = 1),
  # Action button for adding new column
  actionButton("add_column", "Add new column"),
  # Table output
  DTOutput("table")
)


# # Define UI for application that draws a histogram
# ui <- fluidPage(
#   
#   # Application title
#   titlePanel("Angoff"),
#   
#   # Sidebar with a slider input for number of bins 
#   sidebarLayout(
#     sidebarPanel(
#     ),
#     
#     # Show a plot of the generated distribution
#     mainPanel(
# #      plotOutput("distPlot"),
#       dataTableOutput("dat.table")
#     )
#   )
# )