# ==========================================
# Monthly Sales Data Visualization in R
# ==========================================

# Install packages (Run only once)
# install.packages(c("ggplot2", "plotly", "shiny", "dplyr"))

# Load libraries
library(ggplot2)
library(plotly)
library(shiny)
library(dplyr)

# ==========================================
# Dataset 1 : Monthly Sales
# ==========================================

sales_data <- data.frame(
  Month = factor(c("January", "February", "March", "April", "May"),
                 levels = c("January", "February", "March", "April", "May")),
  Sales = c(15000, 18000, 22000, 20000, 23000)
)

# ==========================================
# 1. Line Chart
# ==========================================

line_chart <- ggplot(sales_data,
                     aes(x = Month,
                         y = Sales,
                         group = 1)) +
  geom_line(color = "blue", linewidth = 1.2) +
  geom_point(size = 3, color = "red") +
  labs(
    title = "Monthly Sales Trend",
    x = "Month",
    y = "Sales (in $)"
  ) +
  theme_minimal()

print(line_chart)

# ==========================================
# Dataset 2 : Product Sales
# ==========================================

product_data <- data.frame(
  Product = c("Laptop", "Mobile", "Tablet", "Headphones", "Smart Watch"),
  Sales = c(55000, 72000, 43000, 28000, 35000)
)

# ==========================================
# 2. Bar Chart
# ==========================================

bar_chart <- ggplot(product_data,
                    aes(x = reorder(Product, Sales),
                        y = Sales,
                        fill = Product)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Top Selling Products",
    x = "Products",
    y = "Total Sales ($)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(bar_chart)

# ==========================================
# Dataset 3 : Advertising Budget vs Sales
# ==========================================

advertising_data <- data.frame(
  Advertising_Budget = c(2000, 2500, 3000, 2800, 3500),
  Monthly_Sales = c(15000, 18000, 22000, 20000, 23000)
)

# ==========================================
# 3. Scatter Plot
# ==========================================

scatter_chart <- ggplot(advertising_data,
                        aes(x = Advertising_Budget,
                            y = Monthly_Sales)) +
  geom_point(size = 4, color = "darkgreen") +
  geom_smooth(method = "lm",
              se = FALSE,
              color = "red") +
  labs(
    title = "Advertising Budget vs Monthly Sales",
    x = "Advertising Budget ($)",
    y = "Monthly Sales ($)"
  ) +
  theme_minimal()

print(scatter_chart)

# ==========================================
# Scatter Plot Insight
# ==========================================

cat("\n")
cat("Scatter Plot Insight:\n")
cat("---------------------------------------\n")
cat("1. There is a positive relationship between advertising budget and monthly sales.\n")
cat("2. As the advertising budget increases, sales also tend to increase.\n")
cat("3. The upward trend line indicates a positive correlation.\n")
cat("4. Investing more in advertising may help improve sales performance.\n\n")

# ==========================================
# 4. Interactive Dashboard using Shiny
# ==========================================

ui <- fluidPage(
  
  titlePanel("Monthly Sales Dashboard"),
  
  fluidRow(
    
    column(
      width = 6,
      h3("Monthly Sales Trend"),
      plotlyOutput("linePlot")
    ),
    
    column(
      width = 6,
      h3("Top Selling Products"),
      plotlyOutput("barPlot")
    )
    
  )
  
)

server <- function(input, output) {
  
  output$linePlot <- renderPlotly({
    
    p <- ggplot(sales_data,
                aes(x = Month,
                    y = Sales,
                    group = 1,
                    text = paste("Month:", Month,
                                 "<br>Sales: $", Sales))) +
      geom_line(color = "blue", linewidth = 1.2) +
      geom_point(size = 3, color = "red") +
      labs(
        x = "Month",
        y = "Sales ($)"
      ) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
    
  })
  
  output$barPlot <- renderPlotly({
    
    p <- ggplot(product_data,
                aes(x = reorder(Product, Sales),
                    y = Sales,
                    fill = Product,
                    text = paste("Product:", Product,
                                 "<br>Sales: $", Sales))) +
      geom_bar(stat = "identity") +
      coord_flip() +
      labs(
        x = "Products",
        y = "Sales ($)"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text")
    
  })
  
}

# Run Dashboard
shinyApp(ui, server)

