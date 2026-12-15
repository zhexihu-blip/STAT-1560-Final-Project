source("Data_Cleaning.R")
source("Delay_Summary.R")
source("Delay_Relationships.R")
library(ggplot2)
library(dplyr)
library(tidyr)

#' Estimate Bus Delay Accumulation and Recovery
#'
#' Estimates how bus delays accumulate and recover between stops
#' for selected routes and directions.
#'
#' @param data Cleaned RIPTA dataset containing bus arrival observations.
#' @param top_routes Data frame identifying the routes and directions
#'   to analyze. Must contain Route and Direction.
#' @param delay_col Name of the column containing arrival delays in minutes.
#'   Default is "Delay.Min".
#' @param stop_col Name of the column identifying stop sequence.
#'   Default is "Stop.Sequence".
#' @param date_col Name of the date column. Default is "Date".
#' @param day_col Name of the day-of-week column.
#'   Default is "Day.Of.Week".
#' @param trip_col Name of the column identifying individual trips.
#'   Default is "Trip".
#' @param quantile_level Quantile used to estimate accumulation and
#'   recovery buffers. Default is 0.80.
#'
#' @return A data frame containing average accumulation, accumulation
#'   buffers, accumulation frequency, average recovery, recovery buffers,
#'   recovery frequency, and cumulative estimates by stop.
estimate_delay_changes <- function(data, top_routes,
                                   delay_col = "Delay.Min",
                                   stop_col = "Stop.Sequence",
                                   date_col = "Date",
                                   day_col = "Day.Of.Week",
                                   trip_col = "Trip",
                                   quantile_level = 0.80) {
  
  # Check required columns
  if (!all(c(
    "Route", "Direction", delay_col,
    stop_col, date_col, day_col, trip_col
  ) %in% names(data))) {
    stop("One or more required columns are missing.")
  }
  
  # Check quantile level
  if (!is.numeric(quantile_level) ||
      length(quantile_level) != 1 ||
      is.na(quantile_level) ||
      quantile_level <= 0 ||
      quantile_level >= 1) {
    stop("quantile_level must be between 0 and 1.")
  }
  
  # Keep selected routes
  selected_data <- data %>%
    semi_join(
      top_routes,
      by = c("Route", "Direction")
    )
  
  # Calculate changes within individual trips
  delay_changes <- selected_data %>%
    group_by(
      Route,
      Direction,
      .data[[date_col]],
      .data[[trip_col]]
    ) %>%
    arrange(
      .data[[stop_col]],
      .by_group = TRUE
    ) %>%
    mutate(
      delay_increase = if_else(
        row_number() == 1,
        .data[[delay_col]],
        .data[[delay_col]] -
          lag(.data[[delay_col]])
      ),
      
      # Separate accumulation and recovery
      lateness_accumulation = pmax(delay_increase, 0),
      recovery_amount = pmax(-delay_increase, 0)
    ) %>%
    ungroup()
  
  # Summarize both measures at each stop
  delay_estimates <- delay_changes %>%
    group_by(
      Route,
      Direction,
      .data[[day_col]],
      .data[[stop_col]]
    ) %>%
    summarise(
      
      # Number of observations
      n = sum(!is.na(delay_increase)),
      
      # Lateness accumulation
      average_accumulation = mean(
        lateness_accumulation,
        na.rm = TRUE
      ),
      
      accumulation_buffer = {
        x <- lateness_accumulation
        x <- x[!is.na(x)]
        
        if (length(x) == 0) {
          NA_real_
        } else {
          quantile(
            x,
            probs = quantile_level,
            names = FALSE
          )
        }
      },
      
      accumulation_frequency = mean(
        lateness_accumulation > 0,
        na.rm = TRUE
      ) * 100,
      
      # Delay recovery
      average_recovery = mean(
        recovery_amount,
        na.rm = TRUE
      ),
      
      recovery_buffer = {
        x <- recovery_amount
        x <- x[!is.na(x)]
        
        if (length(x) == 0) {
          NA_real_
        } else {
          quantile(
            x,
            probs = quantile_level,
            names = FALSE
          )
        }
      },
      recovery_frequency = mean(
        recovery_amount > 0,
        na.rm = TRUE
      ) * 100,
      
      .groups = "drop"
    ) 
  
  # Calculate cumulative measures along the route
  delay_results <- delay_estimates %>%
    arrange(
      Route,
      Direction,
      .data[[day_col]],
      .data[[stop_col]]
    ) %>%
    group_by(
      Route,
      Direction,
      .data[[day_col]]
    ) %>%
    mutate(
      cumulative_accumulation = cumsum(accumulation_buffer),
      cumulative_recovery = cumsum(recovery_buffer)
    ) %>%
    ungroup()
  
  return(delay_results)
}




#' Optimize Bus Schedule
#'
#' Finds schedule buffers that improve bus on-time performance
#' by evaluating simulated bus arrival delays.
#'
#' @param data Simulated bus trip data containing arrival delays.
#' @param delay_col Name of the delay column. Default is "Delay.Min".
#' @param stop_col Name of the stop sequence column.
#'   Default is "Stop.Sequence".
#' @param date_col Name of the date column. Default is "Date".
#' @param trip_col Name of the trip identifier column. Default is "Trip".
#' @param day_col Name of the day-of-week column.
#'   Default is "Day.Of.Week".
#' @param early_limit Maximum permitted early arrival threshold
#'   in minutes. Default is -5.
#' @param late_limit Maximum permitted late arrival threshold
#'   in minutes. Default is 5.
#' @param n_simulations Number of simulations used to evaluate
#'   schedule adjustments. Default is 200.
#' @param buffer_step Increment used when testing schedule buffers.
#'   Default is 0.1 minutes and must be greater than zero.
#' @param max_buffer Maximum allowable schedule buffer in minutes.
#'   Default is 60.
#'
#' @return A data frame containing optimized schedule buffers
#'   and resulting on-time performance estimates.


optimize_bus_schedule <- function(
    data,
    delay_col = "Delay.Min",
    stop_col = "Stop.Sequence",
    date_col = "Date",
    trip_col = "Trip",
    day_col = "Day.Of.Week",
    early_limit = -5,
    late_limit = 5,
    n_simulations = 200,
    buffer_step = 0.1,
    max_buffer = 60
) {
  
  required <- c(
    "Route", "Direction", delay_col,
    stop_col, date_col, trip_col, day_col
  )
  
  if (any(is.na(required)) ||
      !all(required %in% names(data))) {
    stop("Missing columns in data.")
  }
  
  if (buffer_step <= 0 || max_buffer <= 0 ||
      n_simulations < 1) {
    stop("Invalid optimization parameters.")
  }
  
  groups <- data %>%
    distinct(Route, Direction, .data[[day_col]])
  
  all_results <- list()
  
  for (g in seq_len(nrow(groups))) {
    
    current_route <- groups$Route[g]
    current_direction <- groups$Direction[g]
    current_day <- groups[[day_col]][g]
    
    historical <- data %>%
      filter(
        Route == current_route,
        Direction == current_direction,
        .data[[day_col]] == current_day
      )
    
    # Calculate actual historical baseline by stop
    historical_baseline <- historical %>%
      filter(!is.na(.data[[delay_col]])) %>%
      group_by(.data[[stop_col]]) %>%
      summarise(
        historical_otp = mean(
          .data[[delay_col]] >= early_limit &
            .data[[delay_col]] <= late_limit
        ) * 100,
        .groups = "drop"
      )
    
    # Identify historical trip profiles
    trip_ids <- historical %>%
      distinct(
        .data[[date_col]],
        .data[[trip_col]]
      ) %>%
      mutate(profile_id = row_number())
    
    if (nrow(trip_ids) == 0) next
    
    historical <- historical %>%
      inner_join(
        trip_ids,
        by = c(date_col, trip_col)
      )
    
    # Bootstrap entire trips
    sampled_ids <- sample(
      trip_ids$profile_id,
      n_simulations,
      replace = TRUE
    )
    
    simulated_data <- bind_rows(
      lapply(seq_along(sampled_ids), function(i) {
        
        historical %>%
          filter(profile_id == sampled_ids[i]) %>%
          mutate(simulated_trip = i)
      })
    )
    
    stops <- sort(unique(simulated_data[[stop_col]]))
    
    previous_buffer <- 0
    
    # Optimize each stop independently
    for (s in stops) {
      
      stop_data <- simulated_data %>%
        filter(
          .data[[stop_col]] == s,
          !is.na(.data[[delay_col]])
        )
      
      if (nrow(stop_data) == 0) next
      
      # Test cumulative buffers starting from previous_buffer
      candidates <- seq(
        previous_buffer,
        max_buffer,
        by = buffer_step
      )
      
      candidates <- unique(c(
        candidates,
        max_buffer
      ))
      
      candidate_otp <- sapply(
        candidates,
        function(buffer) {
          
          adjusted_delay <-
            stop_data[[delay_col]] - buffer
          
          mean(
            adjusted_delay >= early_limit &
              adjusted_delay <= late_limit
          ) * 100
        }
      )
      
      # Select buffer that maximizes OTP
      best_index <- which.max(candidate_otp)
      
      optimal_cumulative <- candidates[best_index]
      
      # Change in buffer between consecutive stops
      segment_buffer <- optimal_cumulative - previous_buffer
      
      # Calculate adjusted performance
      adjusted_delay <-
        stop_data[[delay_col]] - optimal_cumulative
      
      optimized_otp <- mean(
        adjusted_delay >= early_limit &
          adjusted_delay <= late_limit
      ) * 100
      
      early_percentage <- mean(
        adjusted_delay < early_limit
      ) * 100
      
      late_percentage <- mean(
        adjusted_delay > late_limit
      ) * 100
      
      # Retrieve historical baseline for this stop
      historical_otp <- historical_baseline %>%
        filter(.data[[stop_col]] == s) %>%
        pull(historical_otp)
      
      all_results[[length(all_results) + 1]] <-
        data.frame(
          Route = current_route,
          Direction = current_direction,
          Day = as.character(current_day),
          Stop = s,
          historical_otp = historical_otp[1],
          optimized_otp = optimized_otp,
          early_percentage = early_percentage,
          late_percentage = late_percentage,
          segment_buffer = segment_buffer,
          cumulative_buffer = optimal_cumulative,
          improvement = ifelse(
            optimized_otp > historical_otp[1],
            "Yes", "No"
          ),
          n = nrow(stop_data)
        )
      
      previous_buffer <- optimal_cumulative
    }
  }
  
  final_results <- bind_rows(all_results) %>%
    arrange(Route, Direction, Day, Stop)
  
  return(final_results)
}




tiny <- clean_data[clean_data$Route== "1" & clean_data$Direction== "South", ]

optimize <- optimize_bus_schedule(tiny)




plot_otp_comparison <- function(
    optimization_results,
    output_folder = "simulation results comparison"
) {
  
  required <- c(
    "Route", "Direction", "Day", "Stop",
    "historical_otp", "optimized_otp"
  )
  
  if (!all(required %in% names(optimization_results))) {
    stop("Missing required columns in optimization_results.")
  }
  
  # Create folder
  if (!dir.exists(output_folder)) {
    dir.create(output_folder, recursive = TRUE)
  }
  
  # Prepare data
  plot_data <- optimization_results %>%
    mutate(
      Stop = as.numeric(as.character(Stop))
    ) %>%
    arrange(Route, Direction, Day, Stop) %>%
    select(
      Route, Direction, Day, Stop,
      historical_otp, optimized_otp
    ) %>%
    tidyr::pivot_longer(
      cols = c(historical_otp, optimized_otp),
      names_to = "Schedule",
      values_to = "OTP"
    ) %>%
    mutate(
      Schedule = recode(
        Schedule,
        historical_otp = "Historical OTP",
        optimized_otp = "Optimized Simulated OTP"
      )
    )
  
  # Create plot
  otp_plot <- ggplot(
    plot_data,
    aes(
      x = Stop,
      y = OTP,
      color = Schedule,
      group = Schedule
    )
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    
    facet_grid(
      Route + Direction ~ Day
    ) +
    
    scale_x_continuous(
      breaks = sort(unique(plot_data$Stop))
    ) +
    
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 10)
    ) +
    
    labs(
      title = "Historical vs Optimized Simulated OTP",
      x = "Stop Sequence",
      y = "On-Time Performance (%)",
      color = "Schedule"
    ) +
    annotate(
      "text",
      x = Inf,
      y = -Inf,
      label = paste(
        "Stop sequences: 1 to",
        max(plot_data$Stop, na.rm = TRUE)
      ),
      hjust = 1.1,
      vjust = -2,
      size = 3
    ) +
    
    theme_minimal() +
    
    theme(
      legend.position = "bottom",
      strip.text = element_text(size = 8),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank()
    )
  
  # Save plot
  file_path <- file.path(
    output_folder,
    "historical_vs_simulated_otp.png"
  )
  
  ggsave(
    filename = file_path,
    plot = otp_plot,
    width = 16,
    height = 12,
    dpi = 300
  )
  
  print(otp_plot)
  
  message("Plot saved to: ", file_path)
  
  return(otp_plot)
}


plot_otp_comparison(optimize)



x <- estimate_delay_changes(clean_data, tiny)

