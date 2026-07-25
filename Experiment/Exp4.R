library(shiny)

# Product Inventory Dataset
product <- data.frame(
  ProductID = 1:5,
  ProductName = c("Product A","Product B","Product C","Product D","Product E"),
  Quantity = c(250,175,300,200,220),
  Category = c("Electronics","Electronics","Furniture","Furniture","Stationery"),
  Price = c(500,400,700,600,550)
)

# UI
ui <- fluidPage(
  titlePanel("Product Inventory Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("cat", "Select Category",
                  choices = c("All", unique(product$Category)))
    ),
    
    mainPanel(
      tabsetPanel(
        
        # Bar Chart
        tabPanel("Bar Chart",
                 plotOutput("bar")),
        
        # Stacked Bar Chart
        tabPanel("Stacked Bar Chart",
                 plotOutput("stack")),
        
        # Scatter Plot
        tabPanel("Scatter Plot",
                 plotOutput("scatter"),
                 h4("Finding"),
                 verbatimTextOutput("finding")),
        
        # Table
        tabPanel("Inventory Table",
                 tableOutput("table"))
      )
    )
  )
)

# Server
server <- function(input, output){
  
  # Filter Data
  data <- reactive({
    if(input$cat=="All")
      product
    else
      subset(product, Category==input$cat)
  })
  
  # 1. Bar Chart
  output$bar <- renderPlot({
    d <- data()
    
    barplot(d$Quantity,
            names.arg=d$ProductName,
            col="skyblue",
            main="Quantity of Products",
            xlab="Product Name",
            ylab="Quantity Available")
  })
  
  # 2. Stacked Bar Chart
  output$stack <- renderPlot({
    
    t <- xtabs(Quantity ~ Category + ProductName,
               data=product)
    
    barplot(t,
            col=rainbow(nrow(t)),
            legend=rownames(t),
            main="Quantity by Product Category",
            xlab="Products",
            ylab="Quantity")
  })
  
  # 3. Scatter Plot
  output$scatter <- renderPlot({
    
    d <- data()
    
    plot(d$Price,
         d$Quantity,
         pch=19,
         col="blue",
         main="Price vs Quantity",
         xlab="Product Price",
         ylab="Quantity Available")
    
    text(d$Price,
         d$Quantity,
         labels=d$ProductName,
         pos=3)
  })
  
  # Finding
  output$finding <- renderText({
    "Higher-priced products generally have higher inventory quantities in this sample. The dataset shows a slight positive relationship between price and quantity."
  })
  
  # Inventory Table
  output$table <- renderTable({
    data()
  })
  
}

# Run Dashboard
shinyApp(ui, server)