library(shiny)

# Website Traffic Dataset
web <- data.frame(
  Date = as.Date(c("2023-01-01","2023-01-02","2023-01-03",
                   "2023-01-04","2023-01-05")),
  PageViews = c(1500,1600,1400,1650,1800),
  CTR = c(2.3,2.7,2.0,2.4,2.6),
  Likes = c(120,150,110,140,170),
  Shares = c(60,70,50,65,80),
  Comments = c(30,35,25,32,40)
)

# UI
ui <- fluidPage(
  titlePanel("Website Analytics Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("n",
                  "Top N Click-through Rates",
                  min = 1,
                  max = 5,
                  value = 3)
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel("Line Chart",
                 plotOutput("line")),
        
        tabPanel("Bar Chart",
                 plotOutput("bar")),
        
        tabPanel("Stacked Area Chart",
                 plotOutput("area")),
        
        tabPanel("Traffic Table",
                 tableOutput("table"))
      )
    )
  )
)

# Server
server <- function(input, output){
  
  # 1. Line Chart
  output$line <- renderPlot({
    plot(web$Date, web$PageViews,
         type="o",
         pch=19,
         col="blue",
         main="Daily Page Views",
         xlab="Date",
         ylab="Page Views")
  })
  
  # 2. Bar Chart (Top N CTR)
  output$bar <- renderPlot({
    d <- web[order(-web$CTR), ][1:input$n, ]
    
    barplot(d$CTR,
            names.arg=d$Date,
            col="orange",
            main=paste("Top",input$n,"Click-through Rates"),
            xlab="Date",
            ylab="CTR (%)")
  })
  
  # 3. Stacked Area Chart
  output$area <- renderPlot({
    mat <- rbind(web$Likes,
                 web$Shares,
                 web$Comments)
    
    x <- 1:5
    ymax <- colSums(mat)
    
    plot(x, ymax,
         type="n",
         xaxt="n",
         xlab="Date",
         ylab="Interactions",
         main="User Interactions")
    
    axis(1,1:5,format(web$Date,"%d-%b"))
    
    polygon(c(x,rev(x)),
            c(mat[1,],rep(0,5)),
            col="red")
    
    polygon(c(x,rev(x)),
            c(mat[1,]+mat[2,],rev(mat[1,])),
            col="blue")
    
    polygon(c(x,rev(x)),
            c(ymax,rev(mat[1,]+mat[2,])),
            col="green")
    
    legend("topleft",
           legend=c("Likes","Shares","Comments"),
           fill=c("red","blue","green"))
  })
  
  # 4. Table
  output$table <- renderTable({
    web
  })
  
}

# Run Dashboard
shinyApp(ui, server)