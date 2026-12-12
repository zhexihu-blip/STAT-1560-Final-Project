source("Data_Cleaning.R")

#' Gives a summary of delays of the inputted trip_id,
#' If dates or route are given, then the function filters
#' the trip_id that are in the inputted dates and routes.
#' 
trip_delay_summary <- function(data, trip_id, route, date = NULL) 
  {
  
  
  # Filter by trip ID
  trip_data <- data %>%
    filter(as.character(Trip) == as.character(trip_id))
  
  # Filter by route if provided
  if (!is.null(route)) {
    trip_data <- trip_data %>%
      filter(as.character(Route) == as.character(route))
  }
  
  # Filter by date if provided
  if (!is.null(date)) {
    date <- as.Date(date)
    
    trip_data <- trip_data %>%
      filter(Date == date)
  }
  
  # Check whether any observations match the inputs
  if (nrow(trip_data) == 0) {
    stop("No trips found matching the inputted trip, 
         route, and date.")
  }
  
 
  
  summary <- trip_data %>%
    summarise(
      num_trips = n(),
      
      average_delay = mean(Delay.Min, na.rm = TRUE),
      
      median_delay = median(Delay.Min, na.rm = TRUE),
      
      sd_delay = sd(Delay.Min, na.rm = TRUE),
      
      percentage_late =
        mean(Delay.Min > 5, na.rm = TRUE) * 100,
      
      percentage_early =
        mean(Delay.Min < -1, na.rm = TRUE) * 100,
      
      percentage_on_time =
        mean(Delay.Min<= 5 & Delay.Min >= -1, na.rm = TRUE) * 100
    )
  
  return(summary)
}
  
#' Gives a summary of delays of each stop sequence number,
#' If trip_id, dates or route are given, then the function filters
#' the trip_id that have the inputted dates and routes.
#' 
calculate_stop_sequence_delays <- function(data, trip_id = NULL, route = NULL, 
                                             date = NULL) {
    trip_data <- data
    
    if (!is.null(trip_id)) {
      trip_data <- trip_data %>%
      filter(as.character(Trip) == as.character(trip_id))
    }
 
  if (!is.null(route)) {
    trip_data <- trip_data %>%
      filter(as.character(Route) == as.character(route))
  }
  

  if (!is.null(date)) {
    date <- as.Date(date)
    
    trip_data <- trip_data %>%
      filter(Date == date)
  }
  

  if (nrow(trip_data) == 0) {
    stop("No trips found matching the inputted trip, 
         route, and date.")
  }
  
    
    result <- trip_data %>%
      group_by(Date, Route, Trip, Direction, Stop.Sequence) %>%
      summarise(
        average_delay = mean(Delay.Min, na.rm = TRUE),
        
        median_delay = median(Delay.Min, na.rm = TRUE),
        
        num_trips = n(),
        
        .groups = "drop"
      )
    
    return(result)
  }

  


#' Gives a summary of delays of each day of week,
#' If trip_id, dates or route are given, then the function filters
#' the trip_id that have the inputted dates and routes.
  
  calculate_delay_by_DOW <- function(data, trip_id = NULL, route = NULL, 
                                     date = NULL)
    {
    trip_data <- data
    
    if (!is.null(trip_id)) {
      trip_data <- trip_data %>%
        filter(as.character(Trip) == as.character(trip_id))
    }
    
    if (!is.null(route)) {
      trip_data <- trip_data %>%
        filter(as.character(Route) == as.character(route))
    }
    
    
    if (!is.null(date)) {
      date <- as.Date(date)
      
      trip_data <- trip_data %>%
        filter(Date == date)
    }
    
    if (nrow(trip_data) == 0) {
      stop("No trips found matching the inputted trip, 
         route, and date.")
    }
    
    result <- data %>%
      group_by(Day.Of.Week) %>%
      summarise(
        number_of_observations = n(),
        
        average_delay = mean(Delay.Min, na.rm = TRUE),
        
        median_delay = median(Delay.Min, na.rm = TRUE),
        
        total_delay_min = sum(
          pmax(Delay.Min, 0),
          na.rm = TRUE
        ),
        
        percentage_late = mean(
          Delay.Min > 5,
          na.rm = TRUE
        ) * 100,
        
        .groups = "drop"
      )
    
    return(result)
  }
  
  
clean_data <- clean_ripta_data(data)


#' Determines summary delay for a driver
#' Filters based on driver.id, 
#' and uses trip_id, route, and date if provided

driver.id_delay <- function(data,
                            driver.id,
                            trip_id = NULL,
                            route = NULL,
                            date = NULL) {
  trip_data <- data

  trip_data <- trip_data %>%
    filter(
      as.character(Driver.ID) == as.character(driver.id)
    )

  if (!is.null(trip_id)) {
    trip_data <- trip_data %>%
      filter(
        as.character(Trip) == as.character(trip_id)
      )
  }

  if (!is.null(route)) {
    trip_data <- trip_data %>%
      filter(
        as.character(Route) == as.character(route)
      )
  }

  if (!is.null(date)) {
    date <- as.Date(date, format = “%m/%d/%Y”)

    trip_data <- trip_data %>%
      filter(Date == date)
  }

  # Calculate delay statistics for each group
  result <- trip_data %>%
    summarise(
      average_delay = mean(
        Delay.Min,
        na.rm = TRUE
      ),

      median_delay = median(
        Delay.Min,
        na.rm = TRUE
      ),

      # Calculates total delay time
      total_delay_min = sum(
        pmax(Delay.Min, 0),
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  return(result)
}








