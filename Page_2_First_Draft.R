library(shiny)

#UI
ui <- fluidPage(
  
  titlePanel("Exploring the Data"),
  
  fluidRow(
    
    #Left section
    column(3,
           
           #Demographic filters
           h3("Demographic Filters"),
           
           actionButton("reset_demographics", "Reset"),
           
           hr(),
           
           #Supplement analysis
           h3("Supplement analysis"),
           
           actionButton("reset_supplements", "Reset")),
    
    #Right Section
    column(9,
            #Analysis tabs
            tabsetPanel(
              id = "analysis_type",
              tabPanel("Supplement Use", value = "use"),
              tabPanel("Supplement Count", value = "count"),
              tabPanel("Nutrient Totals", value = "nutrients")
              ),
           
            #Population summary
            fluidRow(
              column(3,
                     h4( "Total Participants"),
                     textOutput("total_participants")
                     ),
              column(3,
                     h4("Mean Age"),
                     textOutput("mean_age")
                     ),
              column(3,
                     h4("Interviewed Only"),
                     textOutput("interviewed_only")
                     ),
              column(3,
                     h4("Interviewed & Examined"),
                     textOutput("interviewed_examined")
                     )
            ),
           
            hr(),
           
            #Visualization
            fluidRow(
              column(9,
                     h3((textOutput("plot_title"))),
                     plotOutput("main_plot")),
              column(3,
                     h4("Chart Options"))
            ),
           
            #Results
            h3("Results"),
            tableOutput("summary_table")
            )
           )
    )

#Server
server <- function(input, output) {
  # Visualization title
  output$plot_title <- renderText({
    if (input$analysis_type == "use") {
      "Supplement Use"
      } else if (input$analysis_type == "count") {
      "Supplement Count"
      } else {
      "Nutrient Totals"
    }
  })
  
  #Population Summary
  output$total_participants <- renderText({"TBD"})
  
  output$mean_age <- renderText({"TBD"})
  
  output$interviewed_only <- renderText({"TBD"})
  
  output$interviewed_examined <- renderText({"TBD"})
  
  #Graph placeholder
  output$main_plot <- renderPlot({
    plot.new()
    text(0.5, 0.5, "Graph Placeholder")
  })
  
  #Results table placeholder
  output$summary_table <- renderTable({
    data.frame(
      Group = c("Group 1", "Group 2"),
      n = c(NA, NA),
      Mean = c(NA, NA),
      Max = c(NA, NA),
      Min = c(NA, NA)
    )
  })
}

# Run app
shinyApp(ui = ui, server = server)
