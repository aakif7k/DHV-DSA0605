library(shiny)
library(DT)

# Power Plant Operations Dataset
plant <- data.frame(
  Plant_ID = c(1,2,3,4,5),
  Output_MW = c(120,150,100,170,110),
  Temperature = c(65,70,60,75,62),
  Status = c("Active","Active","Maintenance","Active","Maintenance")
)

ui <- fluidPage(
  
  titlePanel("Energy Plant Monitoring Dashboard"),
  
  fluidRow(
    column(6,
           plotOutput("histPlot")),
    column(6,
           plotOutput("pieChart"))
  ),
  
  fluidRow(
    column(6,
           plotOutput("barChart")),
    column(6,
           plotOutput("scatterPlot"))
  ),
  
  fluidRow(
    column(12,
           DTOutput("plantTable"))
  )
  
)

server <- function(input, output){
  
  # Histogram of Power Output
  output$histPlot <- renderPlot({
    
    hist(
      plant$Output_MW,
      col = "skyblue",
      main = "Histogram of Power Output",
      xlab = "Output (MW)",
      ylab = "Frequency"
    )
    
  })
  
  # Pie Chart of Plant Status
  output$pieChart <- renderPlot({
    
    status <- table(plant$Status)
    
    pie(
      status,
      col = c("lightgreen","orange"),
      main = "Plant Status Distribution"
    )
    
  })
  
  # Bar Chart of Temperature by Plant
  output$barChart <- renderPlot({
    
    barplot(
      plant$Temperature,
      names.arg = plant$Plant_ID,
      col = "steelblue",
      main = "Temperature by Plant",
      xlab = "Plant ID",
      ylab = "Temperature (°C)"
    )
    
  })
  
  # Scatter Plot of Output vs Temperature
  output$scatterPlot <- renderPlot({
    
    plot(
      plant$Output_MW,
      plant$Temperature,
      pch = 19,
      col = "red",
      xlab = "Power Output (MW)",
      ylab = "Temperature (°C)",
      main = "Power Output vs Temperature"
    )
    
    abline(
      lm(Temperature ~ Output_MW, data = plant),
      col = "blue",
      lwd = 2
    )
    
  })
  
  # Interactive Table
  output$plantTable <- renderDT({
    
    datatable(
      plant,
      options = list(pageLength = 5),
      caption = "Power Plant Operations Data"
    )
    
  })
  
}

shinyApp(ui, server)