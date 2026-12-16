# ==============================================================================
# Title:       PC25 Week 17 Final Project - Executive Analytics Dashboard
# Author:      Ariel Clemence Arcangel Prado (Group 01 — PC25)
# File:        03_Executive_Dashboard.R
# ==============================================================================

if (!requireNamespace("shiny", quietly = TRUE)) install.packages("shiny")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
library(shiny)
library(ggplot2)
library(dplyr)

data_path <- "data/processed/05_Cleaned_Dataset.csv"
if (!file.exists(data_path)) data_path <- "05_Cleaned_Dataset.csv"
orders_data <- read.csv(data_path, stringsAsFactors = FALSE)

ui <- fluidPage(
  titlePanel("PC25 Week 17 — E-Commerce Fulfillment & Net Sales Dashboard (USD)"),
  sidebarLayout(
    sidebarPanel(
      selectInput("method_filter", "Shipping Method:",
                  choices = c("All Methods", unique(orders_data$shipping_method)),
                  selected = "All Methods"),
      selectInput("channel_filter", "Sales Channel:",
                  choices = c("All Channels", unique(orders_data$sales_channel)),
                  selected = "All Channels"),
      hr(),
      helpText("Run locally with shiny::runApp('03_Executive_Dashboard.R') from the project folder.")
    ),
    mainPanel(
      fluidRow(
        column(4, wellPanel(h4("Completed USD Orders"), textOutput("kpi_orders"))),
        column(4, wellPanel(h4("Delayed Delivery Rate"), textOutput("kpi_delayed"))),
        column(4, wellPanel(h4("Mean Net Sales (USD)"), textOutput("kpi_sales")))
      ),
      plotOutput("days_plot", height = "300px"),
      plotOutput("trend_plot", height = "260px")
    )
  )
)

server <- function(input, output) {
  filtered <- reactive({
    d <- orders_data
    if (input$method_filter != "All Methods") d <- filter(d, shipping_method == input$method_filter)
    if (input$channel_filter != "All Channels") d <- filter(d, sales_channel == input$channel_filter)
    d
  })
  output$kpi_orders <- renderText(nrow(filtered()))
  output$kpi_delayed <- renderText(sprintf("%.2f%%", mean(filtered()$is_delayed) * 100))
  output$kpi_sales <- renderText(sprintf("USD %.2f", mean(filtered()$net_sales)))
  output$days_plot <- renderPlot({
    ggplot(filtered(), aes(x = shipping_method, y = delivery_days, fill = shipping_method)) +
      geom_boxplot(alpha = 0.8, show.legend = FALSE) +
      labs(title = "Actual Delivery Days by Shipping Method", x = "Shipping Method", y = "Delivery Days") +
      theme_minimal()
  })
  output$trend_plot <- renderPlot({
    m <- filtered() %>%
      mutate(ym = as.Date(paste0(substr(order_date, 1, 7), "-01"))) %>%
      group_by(ym) %>%
      summarise(sales_k = sum(net_sales) / 1000, .groups = "drop")
    ggplot(m, aes(x = ym, y = sales_k)) +
      geom_line(linewidth = 1, color = "#2B5C8F") +
      geom_point(color = "#2B5C8F") +
      labs(title = "Monthly Net Sales Trend (USD Thousands)", x = "Month", y = "Net Sales (USD k)") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
