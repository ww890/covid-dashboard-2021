# Load libraries
library(shiny)
library(tidyverse)
library(lubridate)
library(sf)

# UI options
plotVariable <- c("Individual States", "Individual Regions", "All Regions", "Entire U.S.")
numVars <- c("Cases", "Deaths")

# Load data
us_states <- read_csv("us-states.csv")
us_state_vaccinations <- read_csv("us_state_vaccinations.csv")
us_population <- read_csv("nst-est2019-alldata.csv")

# Clean dates
us_states$date <- ymd(us_states$date)
names(us_states)[names(us_states) == "date"] <- "Date"
names(us_states)[names(us_states) == "state"] <- "State"

# Clean vaccinations
us_state_vaccinations$date <- ymd(us_state_vaccinations$date)
names(us_state_vaccinations)[names(us_state_vaccinations) == "date"] <- "Date"
names(us_state_vaccinations)[names(us_state_vaccinations) == "location"] <- "State"

# Merge
state_data <- merge(us_states, us_state_vaccinations, by = c("Date", "State"), all = TRUE)

# Clean population
names(us_population)[names(us_population) == "NAME"] <- "State"

# Define regions
northeast_states <- c("Connecticut", "Maine", "Massachusetts", "New Hampshire", "Rhode Island", 
                      "Vermont", "New Jersey", "New York", "Pennsylvania")
midwest_states <- c("Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin", "Iowa", "Kansas", 
                    "Minnesota", "Missouri", "Nebraska", "North Dakota", "South Dakota")
south_states <- c("Delaware", "Florida", "Georgia", "Maryland", "North Carolina", "South Carolina", 
                  "Virginia", "District of Columbia", "West Virginia", "Alabama", "Kentucky", 
                  "Mississippi", "Tennessee", "Arkansas", "Louisiana", "Oklahoma", "Texas")
west_states <- c("Arizona", "Colorado", "Idaho", "Montana", "Nevada", "New Mexico", "Utah", 
                 "Wyoming", "Alaska", "California", "Hawaii", "Oregon", "Washington")

# Add regions
state_data$Region <- "Other"
state_data$Region[state_data$State %in% northeast_states] <- "Northeast"
state_data$Region[state_data$State %in% midwest_states] <- "Midwest"
state_data$Region[state_data$State %in% west_states] <- "West"
state_data$Region[state_data$State %in% south_states] <- "South"

# Remove territories
state_data <- state_data[state_data$Region != "Other", ]

# Create region data
region_data <- state_data %>%
  group_by(Date, Region) %>%
  summarize(Cases = sum(cases, na.rm = TRUE),
            Deaths = sum(deaths, na.rm = TRUE),
            .groups = "drop")

# Per capita data
us_population$Region <- "Other"
us_population$Region[us_population$State %in% northeast_states] <- "Northeast"
us_population$Region[us_population$State %in% midwest_states] <- "Midwest"
us_population$Region[us_population$State %in% west_states] <- "West"
us_population$Region[us_population$State %in% south_states] <- "South"
us_population <- us_population[us_population$Region != "Other", ]

stata_capita_data <- merge(us_population, state_data, by = "State", all = TRUE)
stata_capita_data$DeathPerCapita <- stata_capita_data$deaths / stata_capita_data$POPESTIMATE2019
stata_capita_data$CasesPerCapita <- stata_capita_data$cases / stata_capita_data$POPESTIMATE2019

# Load map data with error handling
map_loaded <- FALSE

tryCatch({
  # Check if file exists
  if(!file.exists("us_states_hexgrid.geojson")) {
    stop("File us_states_hexgrid.geojson not found")
  }
  
  # Read the geojson file
  spdf <- st_read("us_states_hexgrid.geojson", quiet = TRUE)
  
  # Clean the google_name field
  spdf$google_name <- gsub(" \\(United States\\)", "", spdf$google_name)
  
  # Create fortified version
  spdf_fortified <- spdf
  
  # Calculate centroids for labels
  centers_geom <- st_centroid(spdf)
  centers <- data.frame(
    x = st_coordinates(centers_geom)[, 1],
    y = st_coordinates(centers_geom)[, 2],
    id = spdf$iso3166_2
  )
  
  # Join with stata_capita_data
  full_data_cart <- left_join(spdf_fortified, stata_capita_data, 
                              by = c("google_name" = "State"))
  
  map_loaded <- TRUE
  message("Map data loaded successfully!")
  
}, error = function(e) {
  message("ERROR loading map data: ", e$message)
  message("Map displays will not be available.")
  message("Make sure 'us_states_hexgrid.geojson' is in the same folder as your R scripts.")
  
  # Create dummy objects so the app doesn't crash
  spdf_fortified <<- NULL
  centers <<- NULL
  full_data_cart <<- NULL
})