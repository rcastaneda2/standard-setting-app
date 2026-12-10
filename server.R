ratings <- readRDS("data\\rater_data.rds")

server <- function(input, output, session) {
  
  # Reactive data frame for ratings
  ratings <- reactiveVal({
    # Load the data frame that contains the second round of ratings
    # Assume it is called ratings and has columns named item, rater1, rater2, ..., ratern
    ratings
    
  })
  
  # Toggle switch to switch between light and dark mode
  output$darkmode <- renderUI({
    toggleSwitch(
      inputId = "darkmode",
      label = "Dark mode",
      value = session$darkmode
    )
  })
  
  # Update CSS rules based on session variable
  observeEvent(input$darkmode, {
    session$darkmode <- input$darkmode
    if (session$darkmode) {
      tags$head(tags$style(HTML("body {background-color: black; color: white;}")))
    } else {
      tags$head(tags$style(HTML("body {background-color: white; color: black;}")))
    }
  })
  
  # Proxy object for table manipulation
  table_proxy <- dataTableProxy("table")
  # Observer for action button
  observeEvent(input$add_column, {
    # Create new vector of rater scores
    new_scores <- c(input$score1, input$score2, ..., input$score10)
    # Add new vector to reactive data frame as new column
    ratings()[[input$new_rater]] <- new_scores
    # Update table output with new column
    table_proxy %>% replaceData(ratings())
  })
  # Table output
  output$table <- renderDT({
    ratings()
  })
  
  # Initialize darkmode to TRUE
  observe({
    updateSwitchInput(session, "darkmode", value = TRUE)
  })
}