library(shiny)
library(tidyverse)

# -------------------------
# UI
# -------------------------
ui <- fluidPage(
  
  # -------------------------
  # COLORFUL BACKGROUND
  # -------------------------
  tags$head(
    tags$style(HTML("
      body {
        background: linear-gradient(135deg, #ff9a9e, #fad0c4);
        font-family: Arial, sans-serif;
      }
      h2 {
        text-align: center;
        color: #222;
      }
      .panel {
        background-color: rgba(255,255,255,0.85);
        padding: 20px;
        border-radius: 10px;
      }
      .slider-wrapper {
        text-align: center;
        margin-bottom: 20px;
      }
    "))
  ),
  
  titlePanel(h2("🌈 Interactive Health Data Web App")),
  
  sidebarLayout(
    sidebarPanel(
      class = "panel",
      
      # Upload CSV file
      fileInput("file1", "Upload Your CSV File",
                accept = c(".csv")),
      
      # Age slider AFTER upload
      uiOutput("ageSliderUI"),
      
      # Gender filter AFTER upload
      selectInput("genderSelect", "Select Gender:",
                  choices = c("Upload file first"), selected = NULL),
      
      # Smoking filter AFTER upload
      selectInput("smokeSelect", "Smoking Status:",
                  choices = c("Upload file first"), selected = NULL)
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Data Table", tableOutput("table")),
        tabPanel("Summary Stats", verbatimTextOutput("summary")),
        tabPanel("Histogram", plotOutput("histPlot")),
        tabPanel("Scatter Plot", plotOutput("scatterPlot"))
      )
    )
  )
)

# -------------------------
# SERVER
# -------------------------
server <- function(input, output, session) {
  
  # Read uploaded file
  df <- reactive({
    req(input$file1)
    read.csv(input$file1$datapath)
  })
  
  # -------------------------
  # Dynamic Age Slider
  # -------------------------
  output$ageSliderUI <- renderUI({
    data <- df()
    
    if(!"Age" %in% names(data)){
      return(h4("⚠ 'Age' column not found in CSV"))
    }
    
    sliderInput("ageRange", "Select Age Range:",
                min = min(data$Age, na.rm = TRUE),
                max = max(data$Age, na.rm = TRUE),
                value = c(min(data$Age, na.rm = TRUE),
                          max(data$Age, na.rm = TRUE)))
  })
  
  # -------------------------
  # Auto-update dropdowns
  # -------------------------
  observe({
    req(df())
    data <- df()
    
    if("Gender" %in% names(data)){
      updateSelectInput(session, "genderSelect",
                        choices = c("All", unique(data$Gender)))
    }
    if("Smoking" %in% names(data)){
      updateSelectInput(session, "smokeSelect",
                        choices = c("All", unique(data$Smoking)))
    }
  })
  
  # -------------------------
  # Filter Data
  # -------------------------
  filteredData <- reactive({
    req(df())
    data <- df()
    
    # Age filter
    if(!is.null(input$ageRange) && "Age" %in% names(data)){
      data <- data[data$Age >= input$ageRange[1] &
                     data$Age <= input$ageRange[2], ]
    }
    
    # Gender filter
    if("Gender" %in% names(data) && input$genderSelect != "All"){
      data <- data[data$Gender == input$genderSelect, ]
    }
    
    # Smoking filter
    if("Smoking" %in% names(data) && input$smokeSelect != "All"){
      data <- data[data$Smoking == input$smokeSelect, ]
    }
    
    data
  })
  
  # -------------------------
  # Outputs
  # -------------------------
  
  output$table <- renderTable({
    filteredData()
  })
  
  output$summary <- renderPrint({
    summary(filteredData())
  })
  
  # Histogram for BMI
  output$histPlot <- renderPlot({
    data <- filteredData()
    if("BMI" %in% names(data)){
      hist(data$BMI, col = "#69b3a2", main = "BMI Distribution",
           xlab = "BMI", border = "white")
    } else {
      plot.new()
      title("⚠ BMI column not found in CSV")
    }
  })
  
  # Scatter Age vs BP
  output$scatterPlot <- renderPlot({
    data <- filteredData()
    if(all(c("Age", "BP") %in% names(data))){
      plot(data$Age, data$BP, pch = 19, col = "#ff6f61",
           xlab = "Age", ylab = "Blood Pressure",
           main = "Age vs BP")
      abline(lm(BP ~ Age, data), col = "blue", lwd = 2)
    } else {
      plot.new()
      title("⚠ Age or BP column missing in CSV")
    }
  })
  
}

# -------------------------
# RUN APP
# -------------------------
shinyApp(ui = ui, server = server)
