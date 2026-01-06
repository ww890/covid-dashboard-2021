library(shiny)

shinyServer(function(input, output, session) {
  
  # Dynamic UI for plot options based on display type
  output$plotOptions1 <- renderUI({
    if(input$displays == "Time Series"){
      tagList(
        radioButtons("fillTypeTime", 
                     "Would you like to display individual states, individual regions, all regions, or the entire U.S.?", 
                     plotVariable),
        radioButtons("yVar", "Pick a Y Variable", numVars)
      )
    } else if(input$displays == "Map") {
      tagList(
        radioButtons("fillTypeMap", "Pick a fill variable", numVars), 
        sliderInput("day", "Pick a Day",
                    min = as.Date("2020-01-21", "%Y-%m-%d"),
                    max = as.Date("2021-04-06", "%Y-%m-%d"),
                    value = as.Date("2020-11-01"), 
                    timeFormat = "%Y-%m-%d",
                    step = 1,
                    animate = animationOptions(interval = 500))
      )
    }
  }) 
  
  # Dynamic UI for state/region selection
  output$plotOptions2 <- renderUI({ 
    if((input$displays == "Time Series" & !is.null(input$fillTypeTime))){
      if (input$fillTypeTime == "Individual States"){
        selectInput("State", "Select the State",
                    choices = list("Alabama", "Alaska", "Arizona", "Arkansas", "California",
                                   "Colorado", "Connecticut", "Delaware", "District of Columbia", "Florida",
                                   "Georgia", "Hawaii", "Idaho", "Illinois", "Indiana",
                                   "Iowa", "Kansas", "Kentucky", "Louisiana", "Maine",
                                   "Maryland", "Massachusetts", "Michigan", "Minnesota", "Mississippi",
                                   "Missouri", "Montana", "Nebraska", "Nevada", "New Hampshire",
                                   "New Jersey", "New Mexico", "New York", "North Carolina", "North Dakota",
                                   "Ohio", "Oklahoma", "Oregon", "Pennsylvania", "Rhode Island",
                                   "South Carolina", "South Dakota", "Tennessee", "Texas", "Utah",
                                   "Vermont", "Virginia", "Washington", "West Virginia", "Wisconsin", "Wyoming"),
                    selected = "California")
      } else if (input$fillTypeTime == "Individual Regions"){
        selectInput("Region", "Select the Region",
                    choices = list("Midwest", "West", "Northeast", "South"),
                    selected = "West")
      }
    }
  })
  
  # Main plot rendering
  output$scatterplot <- renderPlot({
    if(input$displays == "Time Series"){
      if(input$fillTypeTime == "Individual States"){
        if(input$yVar == "Cases"){
          ggplot(subset(state_data, State == input$State)) + 
            geom_area(aes(x = Date, y = cases / 1000, fill = State)) +
            labs(title = paste("COVID Cases in", input$State)) +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Cases (in thousands)") + 
            theme_classic()
        } else if(input$yVar == "Deaths"){
          ggplot(subset(state_data, State == input$State)) + 
            geom_area(aes(x = Date, y = deaths / 1000, fill = State)) +
            labs(title = paste("COVID Deaths in", input$State)) +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Deaths (in thousands)") +
            theme_classic()
        }
      } else if(input$fillTypeTime == "Individual Regions"){
        if(input$yVar == "Cases"){
          ggplot(subset(region_data, Region == input$Region)) + 
            geom_area(aes(x = Date, y = Cases / 1000000, fill = Region)) +
            labs(title = paste("COVID Cases in the", input$Region)) +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Cases (in millions)") +
            theme_classic()
        } else if(input$yVar == "Deaths"){
          ggplot(subset(region_data, Region == input$Region)) + 
            geom_area(aes(x = Date, y = Deaths / 10000, fill = Region)) +
            labs(title = paste("COVID Deaths in the", input$Region)) +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Deaths (in ten thousands)") +
            theme_classic()
        }
      } else if(input$fillTypeTime == "All Regions"){
        if(input$yVar == "Cases"){
          ggplot(region_data) + 
            geom_area(aes(x = Date, y = Cases / 1000000, fill = Region)) +
            labs(title = "COVID Cases in the United States") +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Cases (in millions)") +
            theme_classic()
        } else if(input$yVar == "Deaths"){
          ggplot(region_data) + 
            geom_area(aes(x = Date, y = Deaths / 100000, fill = Region)) +
            labs(title = "COVID Deaths in the United States") +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Deaths (in hundred thousands)") +
            theme_classic()
        }
      } else if(input$fillTypeTime == "Entire U.S."){
        if(input$yVar == "Cases"){
          ggplot(state_data) + 
            geom_area(aes(x = Date, y = cases / 1000000, fill = State)) +
            labs(title = "COVID Cases in the United States") +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Cases (in millions)") +
            theme_classic()
        } else if(input$yVar == "Deaths"){
          ggplot(state_data) + 
            geom_area(aes(x = Date, y = deaths / 100000, fill = State)) +
            labs(title = "COVID Deaths in the United States") +
            scale_x_date(date_breaks = "2 month", date_labels = "%b %Y", name = "Date") +
            scale_y_continuous(expand = c(0, 0), name = "Number of Deaths (in hundred thousands)") +
            theme_classic()
        }
      }
    } else if(input$displays == "Map"){
      # Filter data for specific date
      specific_date_data <- filter(stata_capita_data, Date == input$day)
      
      # Join with map data
      specific_date_plot_data <- spdf_fortified %>%
        left_join(specific_date_data, by = c("google_name" = "State"))
      
      if(input$fillTypeMap == "Cases"){
        # Convert sf to regular dataframe for ggplot
        plot_df <- st_drop_geometry(specific_date_plot_data)
        coords_df <- st_coordinates(st_cast(specific_date_plot_data, "POINT"))
        plot_df <- cbind(plot_df, coords_df)
        
        ggplot(specific_date_plot_data) +
          geom_sf(aes(fill = cases), color = "black") +
          geom_text(data = centers, aes(x = x, y = y, label = id), size = 3) +
          scale_fill_distiller(palette = "RdYlBu", direction = 1, na.value = "grey90") +
          theme_void() +
          labs(title = paste("COVID Cases as of", 
                             month(input$day, label = TRUE, abbr = FALSE), 
                             day(input$day), ",", year(input$day)),
               fill = "Cases")
      } else if(input$fillTypeMap == "Deaths"){
        ggplot(specific_date_plot_data) +
          geom_sf(aes(fill = DeathPerCapita), color = "white") +
          geom_text(data = centers, aes(x = x, y = y, label = id), size = 3) +
          scale_fill_distiller(palette = "Oranges", direction = 1, na.value = "grey90") +
          theme_void() +
          labs(title = paste("COVID Deaths Per Capita as of", 
                             month(input$day, label = TRUE, abbr = FALSE), 
                             day(input$day), ",", year(input$day)),
               fill = "Deaths Per Capita")
      }
    }
  })
})