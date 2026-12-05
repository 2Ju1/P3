library(shiny)
library(plotly)
library(ggplot2)
library(jsonlite)
source("data1_audio_module.R", encoding = "UTF-8")
ui <- fluidPage(
  titlePanel("음향 특성과 글로벌 인기·확산"),
  insight_ui()
)
server <- function(input, output, session) insight_server(input, output)
shinyApp(ui, server)
