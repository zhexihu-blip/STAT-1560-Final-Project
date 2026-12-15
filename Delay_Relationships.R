source("Data_Cleaning.R")
source("Delay_Summary.R")

#' Calculate the relationship between a selected variable and delay
#'
#' The function calculates daily average delays and then fits a separate
#' categorical linear model for each route and direction.
#'
#' @param data The cleaned transit dataset.
#' @param Tested variable name
#'
#' @return A data frame containing the model results and the group with
#'   the highest average delay for each route and direction.


calculate_delay_relationship <- function(data, variable) {
  
  # Checks variable exists
  if (!variable %in% names(data)) {
    stop("The variable '", variable, "' was not found in the dataset.")
  }
  
  # Filters out NA values
  trip_data <- data %>%
    filter(
      !is.na(Delay.Min),
      !is.na(.data[[variable]])
    ) %>%
    # Calculate the average daily delays
    group_by(
      Date,
      Route,
      Direction,
      .data[[variable]]
    ) %>%
    summarise(
      average_delay = mean(Delay.Min),
      .groups = "drop"
    )
  
  results <- trip_data %>%
    group_by(Route, Direction) %>%
    group_modify(~ {
      
      # .x contains the observations for the current
      # route-and-direction combination
      current_data <- .x
      
      # Checks that group has two or more variable categories
      if (nrow(current_data) < 2 ||
          n_distinct(current_data[[variable]]) < 2 ||
          n_distinct(current_data$average_delay) < 2)
        
        # Returns missing model if not enough data
      {
        return(tibble(
          r_squared = NA_real_,
          p_value = NA_real_,
          highest_delay_group = NA_character_,
          highest_average_delay = NA_real_,
          num_groups = nrow(current_data)
        ))
      }
      
      # Runs linear model
      model <- lm(
        average_delay ~ factor(x),
        data = current_data %>%
          mutate(x = .data[[variable]])
      )
      
      # Model's summary statistics
      model_summary <- summary(model)
      
      r_squared <- model_summary$r.squared
      
      f_stat <- model_summary$fstatistic
      
      # Upper-tail p-value
      p_value <- pf(
        f_stat[1],
        f_stat[2],
        f_stat[3],
        lower.tail = FALSE
      )
      
      # Calculates the average delay for each category of the
      # selected variable
      group_summary <- current_data %>%
        group_by(.data[[variable]]) %>%
        summarise(
          avg_delay = mean(average_delay),
          .groups = "drop"
        )
      
      # Category with the highest average delay value
      worst_group <- group_summary %>%
        slice_max(
          avg_delay,
          n = 1,
          with_ties = FALSE
        )
      
      # Returns model results
      tibble(
        r_squared = r_squared,
        p_value = p_value,
        highest_delay_group = as.character(
          worst_group[[variable]][1]
        ),
        highest_average_delay = worst_group$avg_delay,
        num_groups = nrow(group_summary)
      )
      
    }) %>%
    ungroup()
  
  # Return one model result for each route and direction
  return(results)
  
}
z <- calculate_delay_relationship(clean_data, "Stop.Sequence")


#' Determines the 5 route-destination combinations
#' that selected variable can explain variation the most
#'
#' Returns the top combinations ranked by R-squared.

top_delay_relationships <- function(data, variable, top = 5) {
  
  results <- calculate_delay_relationship(data, variable)
  
  top_routes <- results %>%
    group_by(Route, Direction) %>%
    summarise(
      average_r_squared = mean(r_squared, na.rm = TRUE),
      median_r_squared = median(r_squared, na.rm = TRUE),
      num_groups = sum(!is.na(r_squared)),
      .groups = "drop"
    ) %>%
    filter(!is.nan(average_r_squared)) %>%
    arrange(desc(average_r_squared)) %>%
    slice_head(n = top)
  
  return(top_routes)
}


#' Check the distribution of delay values
#'
#' Calculates descriptive statistics and performs a Shapiro-Wilk
#' normality test separately for each route, direction, weekday,
#' and stop-sequence combination.
#'
#' @param data The transit dataset.
#' @param delay_col Name of the delay column.
#' @param stop_col Name of the stop-sequence column.
#' @param date_col Name of the date column.
#' @param day_col Name of the day-of-week column.
#'
#' @return A data frame containing delay statistics and a distribution
#' classification for each group.


check_delay_distributions <- function(data,
                                      delay_col = "Delay.Min",
                                      stop_col = "Stop.Sequence",
                                      date_col = "Date",
                                      day_col = "Day.Of.Week") {
  
  # Check required columns
  if (!all(c(
    "Route", "Direction", delay_col, stop_col, date_col, day_col
  ) %in% names(data))) {
    stop("One or more required columns are missing.")
  }
  
  # Calculate distribution statistics
  distribution_results <- data %>%
    group_by(
      Route,
      Direction,
      .data[[day_col]],
      .data[[stop_col]]
    ) %>%
    summarise(
      
      # Number of observations
      n = sum(!is.na(.data[[delay_col]])),
      
      # Mean and standard deviation
      mean_delay = mean(
        .data[[delay_col]],
        na.rm = TRUE
      ),
      
      sd_delay = sd(
        .data[[delay_col]],
        na.rm = TRUE
      ),
      
      # Shapiro-Wilk normality test
      shapiro_p = {
        x <- .data[[delay_col]]
        x <- x[!is.na(x)]
        # Requires at least 3 observation and 2 unique values
        if (length(x) < 3 ||
            length(unique(x)) < 2) {
          
          NA_real_
          
        } else {
          
          # If sample size greater than 5000,
          # Pick 5000 random observations without replacement
          if (length(x) > 5000) {
            x <- sample(x, 5000)
          }
          
          shapiro.test(x)$p.value
        }
      },
      
      .groups = "drop"
    ) %>%
    
    
    # Classify distributions
    mutate(
      normality = case_when(
        is.na(shapiro_p) ~ "Not tested",
        shapiro_p > 0.05 ~ "No strong evidence against normality",
        TRUE ~ "Evidence against normality"
      ),
      
      distribution_method = case_when(
        !is.na(shapiro_p) & shapiro_p > 0.05 ~ "Normal",
        TRUE ~ "Empirical"
      )
    )
  
  return(distribution_results)
}

y <- check_delay_distributions(clean_data)