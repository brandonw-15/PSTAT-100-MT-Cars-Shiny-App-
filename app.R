#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)

# Define UI for application that draws a histogram
ui <- page_sidebar(
  title = "Interactive Data Explorer",
  sidebar = sidebar("Options:",
                    selectInput("plotType", "Select Plot Type:",
                                choices = c("Scatter Plot", "Histogram", "Box Plot")),
                    
                    # Shows x and y only for Scatter Plot
                    conditionalPanel(
                      condition = "input.plotType == 'Scatter Plot'",
                      selectInput('x', 'X Variable:', choices = names(mtcars), selected = names(mtcars)[1]),
                      selectInput('y', 'Y Variable:', choices = names(mtcars), selected = names(mtcars)[2])
                    ),
                    
                    # Histogram and Box Plot
                    conditionalPanel(
                      condition = "input.plotType != 'Scatter Plot'",
                      selectInput("variable", "Select Variable:", choices = names(mtcars)[!names(mtcars) %in% c("cyl", "vs", "am", "gear", "carb")])
                    ),
                    sliderInput("sampleSize", "Sample Size", min = 1, max = nrow(mtcars), value = nrow(mtcars), step = 1),
                    checkboxInput("randomize", "Randomize sample?", value = FALSE),
                    uiOutput("dynamicSlider")
  ),
  
  plotOutput("plot"),
  verbatimTextOutput("summary")
)

server <- function(input, output) {
  data <- mtcars
  
  var_labels <- c(
    mpg = "Miles per Gallon (mpg)",
    cyl = "Number of Cylinders",
    disp = "Displacement (cu.in.)",
    hp = "Gross Horsepower",
    drat = "Rear Axle Ratio",
    wt = "Weight (per 1000 lbs)",
    qsec = "1/4 Mile Time (sec)",
    vs = "Engine (0 = V-shaped, 1 = straight)",
    am = "Transmission (0 = automatic, 1 = manual)",
    gear = "Number of Forward Gears",
    carb = "Number of Carburetors"
  )
  
  randomized_data <- reactive({
    if (input$randomize) {
      mtcars %>% slice_sample(n = input$sampleSize)
    } else {
      mtcars[1:input$sampleSize, ]
    }
  })
  
  output$dynamicSlider <- renderUI({
    var <- if (input$plotType == "Scatter Plot") input$x else input$variable
    
    if (!is.null(var) && var %in% names(data) && is.numeric(data[[var]])) {
      rng <- range(data[[var]], na.rm = TRUE)
      sliderInput("slider1", paste("Filter", var), 
                  min = floor(rng[1]), max = ceiling(rng[2]), 
                  value = rng)
    } else {
      return(NULL)
    }
  })
  
  # Reactive filtered data
  filtered_data <- reactive({
    sampled_df <- randomized_data()
    var <- if (input$plotType == "Scatter Plot") input$x else input$variable
    
    if (!is.null(var) && var %in% names(sampled_df) && is.numeric(sampled_df[[var]]) && !is.null(input$slider1)) {
      sampled_df[sampled_df[[var]] >= input$slider1[1] & sampled_df[[var]] <= input$slider1[2], ]
    } else {
      data
    }
  })
  
  
  output$plot <- renderPlot({
    data <- filtered_data()
    if (input$plotType == "Scatter Plot") {
      x_var <- input$x
      y_var <- input$y
      
      # Check that both x and y are numeric
      if (is.numeric(data[[x_var]]) && is.numeric(data[[y_var]])) {
        ggplot(data, aes_string(x = x_var, y = y_var)) +
          geom_point(color = "green", size = 3) +
          labs(title = paste("Scatter Plot of", var_labels[[y_var]], "vs", var_labels[[x_var]]),
               x = var_labels[[x_var]], y = var_labels[[y_var]])
      } else {
        ggplot() +
          annotate("text", x = 0.5, y = 0.5, 
                   label = "Scatter Plot requires numeric X and Y variables", size = 6) +
          theme_void()
      }
      
    } else if (input$plotType == "Histogram") {
      var <- input$variable
      if (is.numeric(data[[var]])) {
        ggplot(data, aes_string(x = var)) +
          geom_histogram(fill = "yellow", color = "black", bins = 30) +
          labs(title = paste("Histogram of", var_labels[[var]]), x = var_labels[[var]], y = "Count")
      } else {
        ggplot() +
          annotate("text", x = 0.5, y = 0.5, 
                   label = "Histogram requires a numeric variable", size = 6) +
          theme_void()
      }
      
    } else if (input$plotType == "Box Plot") {
      var <- input$variable
      if (is.numeric(data[[var]])) {
        ggplot(data, aes(x = "", y = .data[[var]])) +
          geom_boxplot(fill = "orange", color = "black") +
          labs(title = paste("Box Plot of", var_labels[[var]]), x = "", y = var_labels[[var]]) +
          theme_minimal()
      } else {
        ggplot() +
          annotate("text", x = 0.5, y = 0.5, 
                   label = "Boxplot requires a numeric variable", size = 6) +
          theme_void()
      }
    }
  })
  
  output$summary <- renderPrint({
    summary_data <- filtered_data()
    if (input$plotType == "Scatter Plot") {
      x_var <- input$x
      y_var <- input$y
      list(
        X_Summary = summary(summary_data[[x_var]]),
        Y_Summary = summary(summary_data[[y_var]])
      )
    } else {
      var <- input$variable
      summary(summary_data[[var]])
    }
  })
}

# Run the application 
shinyApp(ui = ui, server = server)