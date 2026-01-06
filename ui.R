# Background
# Covid-19 has completely changed the way we live and think today.
# After being forced to stay inside and continue school virtually, and since there is easily accessible, recent data we can work with, we decided to create a Shiny Application that would allow users to visualize a year's worth of Covid-19 data in the United States.
# We focused on the cases and deaths within each state, region and the entire U.S. as a whole.
# We used the most recently updated data provided by the New York Times that started on January 21, 2020 and went until April 6, 2021.
# For the map-based display we also used census data that would help illustrate the cases and deaths as a percentage of the population of the state.
# There are two main sections to our app, the time series displays and the map-based displays.
# When opening our app, you are greeted with the map-based display in the form of a cartogram.
# Here users will be able to choose if they would like to see the cases or deaths up until a certain day (slider).
# You can also elect to pivot to visit the time series displays, after which you can view the case or death data in individual states, individual regions, all regions, or the entire US.
# Given the structure of our code, it would be an easy change to add in other data pertaining to Covid-19, such as the vaccination rate and mask wearing, which we leave to future application updates.

library(shiny)

shinyUI(fluidPage(
  
  titlePanel("COVID-19 Data Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      radioButtons("displays", "Choose Display Type:",
                   selected = "Time Series",
                   choiceNames = list("Map", "Time Series"), 
                   choiceValues = list("Map", "Time Series")),
      uiOutput("plotOptions1"),
      uiOutput("plotOptions2")
    ),
    
    mainPanel(
      plotOutput("scatterplot", click = "click_point", brush = "brush_box"),
      tableOutput("tableInfo"),
      dataTableOutput("brushedInfo")
    )
  )
))