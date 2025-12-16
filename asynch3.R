library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Cluster Sampling – Population Mean Estimation"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("N", "Total Number of Clusters", value = 20),
      numericInput("B", "Allowable Error (B)", value = 2),
      selectInput("conf", "Confidence Level",
                  choices = c("90%" = 1.645, "95%" = 1.96, "99%" = 2.576)),
      actionButton("calc", "Calculate")
    ),
    
    mainPanel(
      verbatimTextOutput("result"),
      plotOutput("clusterPlot")
    )
  )
)

server <- function(input, output) {
  
  output$result <- renderText({
    Z <- as.numeric(input$conf)
    B <- input$B
    
    Sc <- c(12, 15, 10, 18)   # cluster variances
    cost <- c(1, 2, 1.5, 2)
    
    n <- ceiling((Z^2 * sum(Sc^2 * cost)) / B^2)
    
    paste("Required Number of Clusters:", n)
  })
  
  output$clusterPlot <- renderPlot({
    Z <- as.numeric(input$conf)
    B <- input$B
    
    Sc <- c(12, 15, 10, 18)
    cost <- c(1, 2, 1.5, 2)
    
    n <- ceiling((Z^2 * sum(Sc^2 * cost)) / B^2)
    
    clusters <- 1:input$N
    selected <- ifelse(clusters <= n, 1, 0)
    
    df <- data.frame(Cluster = clusters, Selected = selected)
    
    ggplot(df, aes(Cluster, Selected)) +
      geom_point(size = 3) +
      labs(title = "Cluster Sampling Design",
           y = "Selected (1 = Yes, 0 = No)")
  })
}

shinyApp(ui, server)
