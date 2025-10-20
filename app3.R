library(shiny)
library(ggplot2)
library(dplyr)
library(lubridate)
#library(macleish)
library(rsconnect)

rsconnect::setAccountInfo(
  name='bahar1994',
  token='585BCD8818F5D301E90AC7BFF7ECE402',
  secret='d4WWZy7Fofkp3dN7CZEB/hoxDRHFRuO0lpmEAyRw'
)


whately_2015 <- readRDS("whately_2015.rds")
orchard_2015 <- readRDS("orchard_2015.rds")

whately_2015$station <- "Whately"
orchard_2015$station <- "Orchard"

# Add missing columns to orchard_2015
if(!"solar_radiation" %in% colnames(orchard_2015)) {
  orchard_2015$solar_radiation <- NA
}

weather_data <- bind_rows(whately_2015, orchard_2015)

ui <- fluidPage(
  titlePanel("MacLeish Weather Data Time Series"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("station", "Select Station:",
                  choices = c("Whately", "Orchard")),
      dateRangeInput("dates", "Select Date Range:",
                     start = min(weather_data$when),
                     end = max(weather_data$when),
                     min = min(weather_data$when),
                     max = max(weather_data$when)),
      selectInput("variable", "Select Variable:",
                  choices = c("Temperature" = "temperature",
                              "Wind Speed" = "wind_speed",
                              "Relative Humidity" = "rel_humidity",
                              "Pressure" = "pressure",
                              "Rainfall" = "rainfall",
                              "Solar Radiation" = "solar_radiation"))
    ),
    
    mainPanel(
      plotOutput("timeSeriesPlot")
    )
  )
)

server <- function(input, output) {
  
  filtered_data <- reactive({
    weather_data %>%
      filter(station == input$station,
             when >= input$dates[1],
             when <= input$dates[2]) %>%
      select(when, value = all_of(input$variable))
  })
  
  output$timeSeriesPlot <- renderPlot({
    data <- filtered_data()
    
    ggplot(data, aes(x = when, y = value)) +
      geom_line(na.rm = TRUE) +
      labs(title = paste(input$variable, "at", input$station, "Station"),
           x = "Date", y = input$variable) +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
#one irregualtion is there is no column for solar radiation in orchard, also there is strange outlier in orchard for tempreture

