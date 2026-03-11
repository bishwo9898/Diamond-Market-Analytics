library(shiny)
library(ggplot2)
library(tidyverse)
library(DT)

data(diamonds)

# Price prediction model
price_model <- lm(
  price ~ carat + cut + color + clarity,
  data = diamonds
)

ui <- fluidPage(
  
  titlePanel("Diamond Market Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        "cut_choice",
        "Select Diamond Cut:",
        choices = unique(diamonds$cut),
        selected = "Ideal"
      ),
      
      sliderInput(
        "price_range",
        "Price Range:",
        min = min(diamonds$price),
        max = max(diamonds$price),
        value = c(500, 5000)
      ),
      
      sliderInput(
        "carat_range",
        "Carat Range:",
        min = min(diamonds$carat),
        max = max(diamonds$carat),
        value = c(0.2, 2)
      ),
      
      selectInput(
        "leaderboard_metric",
        "Leaderboard Metric:",
        choices = c(
          "Best Value Diamonds",
          "Most Expensive Diamonds",
          "Largest Diamonds"
        )
      ),
      
      hr(),
      
      h4("Price Prediction Tool"),
      
      numericInput(
        "pred_carat",
        "Carat:",
        value = 1,
        min = 0.1,
        max = 5,
        step = 0.1
      ),
      
      selectInput(
        "pred_cut",
        "Cut:",
        choices = unique(diamonds$cut)
      ),
      
      selectInput(
        "pred_color",
        "Color:",
        choices = unique(diamonds$color)
      ),
      
      selectInput(
        "pred_clarity",
        "Clarity:",
        choices = unique(diamonds$clarity)
      ),
      
      actionButton(
        "predict_price",
        "Predict Price"
      )
      
    ),
    
    mainPanel(
      
      h3("Predicted Diamond Price"),
      textOutput("predicted_price"),
      
      hr(),
      
      h3("Market Insights"),
      
      fluidRow(
        column(3, h4("Average Price"), textOutput("avg_price")),
        column(3, h4("Average Carat"), textOutput("avg_carat")),
        column(3, h4("Best Value Cut"), textOutput("best_cut")),
        column(3, h4("Total Diamonds"), textOutput("total_diamonds"))
      ),
      
      hr(),
      
      plotOutput("pricePlot"),
      plotOutput("caratPlot"),
      
      h3("Diamond Leaderboard"),
      DT::dataTableOutput("leaderboard")
      
    )
    
  )
  
)

server <- function(input, output) {
  
  filtered_data <- reactive({
    
    diamonds %>%
      filter(
        cut == input$cut_choice,
        price >= input$price_range[1],
        price <= input$price_range[2],
        carat >= input$carat_range[1],
        carat <= input$carat_range[2]
      ) %>%
      mutate(value_score = carat / price)
    
  })
  
  # Market insights
  
  output$avg_price <- renderText({
    round(mean(filtered_data()$price), 2)
  })
  
  output$avg_carat <- renderText({
    round(mean(filtered_data()$carat), 2)
  })
  
  output$best_cut <- renderText({
    
    filtered_data() %>%
      group_by(cut) %>%
      summarise(avg_value = mean(value_score)) %>%
      arrange(desc(avg_value)) %>%
      slice(1) %>%
      pull(cut)
    
  })
  
  output$total_diamonds <- renderText({
    nrow(filtered_data())
  })
  
  # Leaderboard
  
  leaderboard_data <- reactive({
    
    df <- filtered_data()
    
    if (input$leaderboard_metric == "Best Value Diamonds") {
      
      df %>%
        arrange(desc(value_score)) %>%
        select(price, carat, cut, color, clarity, value_score) %>%
        head(20)
      
    } else if (input$leaderboard_metric == "Most Expensive Diamonds") {
      
      df %>%
        arrange(desc(price)) %>%
        select(price, carat, cut, color, clarity) %>%
        head(20)
      
    } else {
      
      df %>%
        arrange(desc(carat)) %>%
        select(price, carat, cut, color, clarity) %>%
        head(20)
      
    }
    
  })
  
  # Plots
  
  output$pricePlot <- renderPlot({
    
    ggplot(filtered_data(),
           aes(x = price, y = value_score)) +
      geom_point(alpha = 0.3) +
      labs(
        title = "Diamond Value vs Price",
        x = "Price",
        y = "Value Score (Carat / Price)"
      )
    
  })
  
  output$caratPlot <- renderPlot({
    
    ggplot(filtered_data(),
           aes(x = carat, fill = cut)) +
      geom_histogram(bins = 30) +
      labs(
        title = "Carat Size Distribution",
        x = "Carat",
        y = "Count"
      )
    
  })
  
  # Leaderboard table
  
  output$leaderboard <- DT::renderDataTable({
    
    DT::datatable(
      leaderboard_data(),
      options = list(pageLength = 10)
    )
    
  })
  
  # Price prediction
  
  observeEvent(input$predict_price, {
    
    new_diamond <- data.frame(
      carat = input$pred_carat,
      cut = input$pred_cut,
      color = input$pred_color,
      clarity = input$pred_clarity
    )
    
    predicted <- predict(price_model, newdata = new_diamond)
    
    output$predicted_price <- renderText({
      paste("Estimated Market Price: $", round(predicted, 2))
    })
    
  })
  
}

shinyApp(ui = ui, server = server)