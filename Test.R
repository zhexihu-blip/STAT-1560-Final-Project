source("Data_Cleaning.R")
source("Delay_Summary.R")
source("Delay_Relationships.R")
source("Simulation.R")

# Small example with three Mondays and three Tuesdays per route
test_data <- data.frame(
  Route = rep(c("1", "2"), each = 6),
  Direction = "South",
  Date = as.Date("2026-11-02") + rep(c(0, 7, 14, 1, 8, 15), 2),
  Day.Of.Week = rep(c("Mon", "Tue"), each = 3, times = 2),
  Stop.Sequence = 1,
  Delay.Min = c(1, 2, 3, 5, 6, 7, 7, 9, 11, 8, 10, 12)
)

# 1. Route 1 averages 2 minutes on Monday and 6 on Tuesday.
model <- calculate_delay_relationship(test_data, "Day.Of.Week")
route1 <- model[model$Route == "1", ]

stopifnot(nrow(model) == 2, nrow(route1) == 1)
stopifnot(route1$highest_delay_group == "Tue")
stopifnot(route1$highest_average_delay == 6)
stopifnot(abs(route1$r_squared - 6/7) < 0.000001)

# 2. Route 2 has longer delays, but weekday explains more on Route 1.
top <- top_delay_relationships(test_data, "Day.Of.Week", top = 1)
stopifnot(nrow(top) == 1, top$Route == "1")

# 3. The delays 1, 2, 3 have mean 2 and sample standard deviation 1.
monday <- test_data[1:3, ]
stats_mon <- check_delay_distributions(monday)
stopifnot(
  nrow(stats_mon) == 1,
  stats_mon$mean_delay[1] == 2,
  stats_mon$sd_delay[1] == 1,
  !is.na(stats_mon$shapiro_p[1])
)

# 4. With only Mondays, the model cannot compare weekdays.
one_day <- calculate_delay_relationship(monday, "Day.Of.Week")
stopifnot(is.na(one_day$r_squared),is.na(one_day$p_value))

# 5. Three identical delays should skip the Shapiro-Wilk test.
monday$Delay.Min <- c(4, 4, 4)
constant <- check_delay_distributions(monday)
stopifnot(is.na(constant$shapiro_p),constant$normality == "Not tested")

message("All five delay relationship checks passed.")


# Test: Delay classification with endpoints and NA
delay_test <- data.frame(
  Route = rep("1", 5),
  Direction = rep("North", 5),
  Date = as.Date(rep("2026-01-01", 5)),
  Trip = rep("T1", 5),
  Stop.Sequence = 1:5,
  Delay.Min = c(-6, -5, 5, 6, NA),
  Day.Of.Week = rep("Thu", 5)
)

result <- check_delay_distributions(delay_test)

# Expected percentages:
# Early: -6 = 1 out of 4 = 25%
# On time: -5 and +5 = 2 out of 4 = 50%
# Late: +6 = 1 out of 4 = 25%
stopifnot(
  result$percent_early == 25,
  result$percent_on_time == 50,
  result$percent_late == 25
)

zero_buffer_steps <- optimize_bus_schedule(clean_data, buffer_step = 0)
