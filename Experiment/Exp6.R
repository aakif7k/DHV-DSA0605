library(shiny)

# Dataset
sales <- data.frame(
  ProductID = c(1,2,3),
  ProductName = c("Product A","Product B","Product C"),
  January = c(2000,1500,1200),
  February = c(2200,1800,1400),
  March = c(2400,1600,1100)
)

# UI
ui <- fluidPage(
  titlePanel("Product Sales Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("product","Select Product",
                  choices = c("All", sales$ProductName))
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Grouped Bar Chart", plotOutput("bar")),
        tabPanel("Stacked Area Chart", plotOutput("area")),
        tabPanel("Sales Table", tableOutput("table"))
      )
    )
  )
)

# Server
server <- function(input, output){
  
  data <- reactive({
    if(input$product == "All")
      sales
    else
      subset(sales, ProductName == input$product)
  })
  
  # 1. Grouped Bar Chart
  output$bar <- renderPlot({
    d <- data()
    m <- as.matrix(d[,3:5])
    
    barplot(m,
            beside = TRUE,
            names.arg = d$ProductName,
            col = c("red","blue","green"),
            main = "First Quarter Product Sales",
            xlab = "Products",
            ylab = "Sales")
    
    legend("topleft",
           legend = c("January","February","March"),
           fill = c("red","blue","green"))
  })
  
  # 2. Stacked Area Chart
  output$area <- renderPlot({
    mat <- t(as.matrix(sales[,3:5]))
    
    x <- 1:3
    y1 <- mat[,1]
    y2 <- if(ncol(mat)>=2) y1 + mat[,2] else y1
    y3 <- if(ncol(mat)>=3) y2 + mat[,3] else y2
    
    plot(x, y3, type="n",
         xaxt="n",
         xlab="Months",
         ylab="Sales",
         main="Overall Sales Trend")
    
    axis(1,1:3,c("Jan","Feb","Mar"))
    
    polygon(c(x,rev(x)), c(y1,rep(0,3)), col="red")
    if(ncol(mat)>=2)
      polygon(c(x,rev(x)), c(y2,rev(y1)), col="blue")
    if(ncol(mat)>=3)
      polygon(c(x,rev(x)), c(y3,rev(y2)), col="green")
    
    legend("topleft",
           legend=sales$ProductName,
           fill=c("red","blue","green"))
  })
  
  # 3. Sales Table
  output$table <- renderTable({
    data()
  })
}

# Run Dashboard
shinyApp(ui, server)