library(shiny)

# Employee Performance Dataset
emp <- data.frame(
  EmployeeID = 1:5,
  Department = c("Sales","HR","Marketing","Sales","HR"),
  Years = c(5,3,7,4,2),
  Score = c(85,92,78,90,76)
)

# UI
ui <- fluidPage(
  titlePanel("Employee Performance Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("dept","Select Department",
                  choices = c("All", unique(emp$Department)))
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Line Chart", plotOutput("line")),
        tabPanel("Bar Chart", plotOutput("bar")),
        tabPanel("Scatter Plot",
                 plotOutput("scatter"),
                 h4("Insights"),
                 verbatimTextOutput("insight")),
        tabPanel("Employee Table",
                 tableOutput("table"))
      )
    )
  )
)

# Server
server <- function(input, output){
  
  data <- reactive({
    if(input$dept=="All")
      emp
    else
      subset(emp, Department==input$dept)
  })
  
  # 1. Line Chart
  output$line <- renderPlot({
    d <- data()
    plot(d$Years, d$Score,
         type="o",
         pch=19,
         col="blue",
         main="Employee Performance Trend",
         xlab="Years of Service",
         ylab="Performance Score")
    legend("bottomright",
           legend="Performance",
           col="blue",
           lty=1,
           pch=19)
  })
  
  # 2. Bar Chart
  output$bar <- renderPlot({
    barplot(table(data()$Department),
            col="skyblue",
            main="Employees by Department",
            xlab="Department",
            ylab="Number of Employees")
  })
  
  # 3. Scatter Plot
  output$scatter <- renderPlot({
    d <- data()
    plot(d$Years, d$Score,
         pch=19,
         col="red",
         main="Years of Service vs Performance",
         xlab="Years of Service",
         ylab="Performance Score")
    text(d$Years, d$Score,
         labels=d$EmployeeID,
         pos=3)
  })
  
  # Insights
  output$insight <- renderText({
    "Employees with more years of service generally tend to have higher performance scores, although there are a few variations due to the small dataset."
  })
  
  # Employee Table
  output$table <- renderTable({
    data()
  })
}

# Run Dashboard
shinyApp(ui, server)