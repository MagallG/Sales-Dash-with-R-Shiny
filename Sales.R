#Libraries Import
library(shiny)
library(tidyverse)
library(bslib)
library(gridExtra)

#Data Import and pre processing
econ <- read.csv("C:/Users/Dell/Desktop/Data_Science_Repository/Rshiny/Sales/visualization.csv")
econ <- as.data.frame(econ)
econ <- econ %>% 
  mutate(Month = factor(Month,
                    levels = month.abb,
                    ordered = TRUE)
  ) #Convert months to ordered factors

#Define UI#
ui <- fluidPage(
  titlePanel("Sales Review"), #App title
  
  sidebarLayout(
  sidebarPanel(tableOutput(outputId = "summary")),#Side panel for summary of key indicators.
  
  mainPanel(plotOutput(outputId = "allecon") #Main panel will house the visuals
)))
    

#Server function
server <- function(input,output, session) {
  
  #Output for side panel
  output$summary <- renderTable({
    mnA <- round(mean(econ$Sales_A))
    mnB <- round(mean(econ$Sales_B))
    sumAll <- sum(econ$Overall_sales)
    sumPrf <- sum(econ$Profit)
    ratio <- round((sumPrf/sumAll)*100)
    
    Perfomance_Indicator <- c("A sales average","B sales average", "Total Sales(A&B)", "Total Profit", "Profit ratio" )
    Values <- c(mnA, mnB, sumAll, sumPrf,ratio)
    tab <- as.data.frame(cbind(Perfomance_Indicator,Values))
  })
  
  #Output for main panel
  output$allecon <- renderPlot({
    g1 <- ggplot(econ, aes(x=Month, y=Sales_A, color=Month)) + 
      geom_point() + theme(legend.position="none") +
      labs(title = "Sales by Agent A",x = "Months of the Year",y = "Sales") 
    
    
    g2 <- ggplot(econ, aes(x=Month, y=Sales_B, color= Month)) + 
      geom_point() + theme(legend.position="none") +
      labs(title = "Sales by Agent B", x = "Months of the Year",y = "Sales")
    
    
    g3 <- ggplot(econ , aes(x=Month, y = Overall_sales)) +  
      geom_col(fill = "slateblue") +
      labs(title = "Total monthly Sales",x = "Months of the Year",y = "Total Sales") +
      theme_minimal()
    
    g4 <- ggplot(econ, aes(x = Month, y = Profit, group = 1)) +
      geom_line(color = "red") +
      labs(title = "Profit overtime",x = "Months of the Year",y = "Profit earned") +
      theme_minimal()
    
    grid.arrange(g3, arrangeGrob(g1, g2, ncol=2), g4, nrow = 3)
  }, height = 600)
  
}

#Shiny object
shinyApp(ui = ui, server = server)