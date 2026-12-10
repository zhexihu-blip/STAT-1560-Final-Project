library(dplyr)
library(lubridate)
data <- read.csv("otp_simulated.csv")



clean_ripta_data <- function(data) {
  
  data <- data %>%
    mutate(
      # Convert date
      Date = as.Date(Date),
      
      # Convert scheduled and actual arrival times
      Scheduled.Time = ymd_hms(Scheduled.Time),
      Actual.Arrival.Time = ymd_hms(Actual.Arrival.Time),
      
      # Convert categorical variables to factors
      Driver.ID = as.factor(Driver.ID),
      Route = as.factor(Route),
      Trip = as.factor(Trip),
      RunId = as.factor(RunId),
      Direction = as.factor(Direction),
      Stop = as.factor(Stop),
      
      # Convert numerical variables
      Stop.Sequence = as.numeric(Stop.Sequence),
      Delay.Sec = as.numeric(Delay.Sec),
      Delay.Min = Delay.Sec / 60,
      
      # Create additional time variables
      Day.Of.Week = wday(Date, label = TRUE),
      Scheduled.Hour = hour(Scheduled.Time),
      Actual.Hour = hour(Actual.Arrival.Time)
    )
  
  return(data)
}

