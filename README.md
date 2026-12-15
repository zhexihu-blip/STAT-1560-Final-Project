# RIPTA Bus On-Time Performance Analysis

## 1. Project Purpose

The purpose of this project is to analyze Rhode Island Public Transit Authority (RIPTA) bus delays and investigate ways to improve bus on-time performance.

Our main research questions are:

- How do bus delays vary across routes and directions?
- Are delays associated with the day of the week, time of day, stop sequence, or driver?
- How do delays accumulate or recover as a bus progresses along its route?
- Can schedule adjustments improve the percentage of buses arriving on time?

We use simulated RIPTA bus data to examine historical delay patterns, identify factors associated with delays, and simulate alternative schedules. The ultimate goal is to determine whether strategically adding time to scheduled arrivals can improve on-time performance.

For the schedule analysis, a bus is considered on time when it arrives no more than 5 minute early and no more than 5 minutes late. 

## 2. Repository Structure

The repository contains the following files and folders:

```text
STAT-1560-Final-Project/
│
├── Data_Cleaning.R
├── Delay_Summary.R
├── Delay_Relationships.R
├── Simulation.R
├── Test.R
├── README.md
│
├── otp_simulated.csv
│
└── simulation results comparison/
    └── Historical and simulated schedule comparisons
```

### Description of Files

**Data_Cleaning.R**

- Imports the simulated RIPTA dataset.
- Converts dates, arrival times, categorical variables, and numerical variables into appropriate formats.
- Creates additional variables, including delay in minutes, day of the week, scheduled hour, and actual arrival hour.
- Contains the `clean_ripta_data()` function.

**Delay_Summary.R**

- Summarizes delays for individual trips.
- Calculates average delay, median delay, and standard deviation.
- Calculates the percentage of early, on-time, and late arrivals.
- Examines delay patterns across stops and routes.

**Delay_Relationships.R**

- Examines the relationship between bus delays and explanatory variables.
- Evaluates variables such as route, direction, day of the week, time of day, stop sequence, and driver.
- Uses linear models to calculate R-squared values and p-values.
- Identifies the groups associated with the highest average delays.

**Simulation.R**

- Estimates how delays accumulate and recover between stops.
- Estimates schedule buffers using historical delay patterns.
- Simulates bus trips using historical observations.
- Optimizes schedule adjustments to improve on-time performance.
- Compares historical and optimized schedule performance.
- Produces visual comparisons of historical and simulated results.

**Test.R**

- Contains checks for the project's main functions.
- Tests calculations, function outputs, and input validation.

**simulation results comparison/**

- Stores visualizations and results comparing historical and simulated schedule performance.

## 3. How to Run the Project

### Requirements

The project uses R and the following packages:

```r
install.packages(c(
  "dplyr",
  "lubridate",
  "ggplot2",
  "tidyr"
))
```

### Step 1: Set the Working Directory in Github

Make sure `otp_simulated.csv` is available in the project root directory, alongside the R scripts. If the dataset is not included in the repository, obtain the project dataset separately and place it there.

### Step 2: Load the Functions

Run the following commands in R:

```r
source("Data_Cleaning.R")
source("Delay_Summary.R")
source("Delay_Relationships.R")
source("Simulation.R")
```

These scripts load the functions needed for data cleaning, delay analysis, and schedule simulation.

### Step 3: Clean the Data

```r
clean_data <- clean_ripta_data(data)
```

This prepares the dataset for the remaining analyses.

### Step 4: Analyze Delay Patterns

For example, to examine the relationship between weekday and delay:

```r
weekday_results <- calculate_delay_relationship(
  clean_data,
  variable = "Day.Of.Week"
)

print(weekday_results)
```

To identify the strongest delay relationships:

```r
top_results <- top_delay_relationships(
  clean_data,
  variable = "Day.Of.Week",
  top = 5
)

print(top_results)
```

### Step 5: Simulate Schedule Improvements

The simulation workflow uses historical delay observations to estimate delay accumulation and recovery, simulate trips, and evaluate schedule adjustments.

The main simulation functions are available in `Simulation.R`. Their inputs include the cleaned dataset, selected routes, estimated delay distributions, and schedule optimization parameters.

For example, the schedule optimization function allows users to adjust parameters such as the target on-time percentage, early and late arrival limits, number of simulations, and maximum schedule buffer.

## 4. Running the Tests

The project includes a separate testing script named `Test.R`.

The testing script uses `stopifnot()` to compare actual function outputs with expected results. If all checks pass, the script finishes without an error. If a check fails, R reports an error at the corresponding assertion.

### What the Tests Verify

**Test 1: Delay relationship calculations**

Checks that the weekday delay analysis correctly identifies Tuesday as the highest-delay group for Route 1 and calculates the expected average delay and R-squared value.

**Test 2: Ranking delay relationships**

Checks that `top_delay_relationships()` correctly identifies the route with the strongest relationship when selecting the top result.

**Test 3: Delay distribution statistics**

Checks that `check_delay_distributions()` correctly calculates the mean and sample standard deviation for a small dataset. It also verifies that the Shapiro-Wilk test produces a non-missing p-value when the sample is suitable.

These tests use deliberately small datasets so that the expected results can be calculated and checked manually.

## 5. Group Collaboration and Contributions

### Overall Design

We first established the research objective of understanding RIPTA bus delays and identifying opportunities to improve schedule reliability, and divided the project into connected components: data preparation, descriptive delay analysis, examination of factors associated with delays, and schedule simulation.

### Individual Contributions


- **[Rex]:** [Started the Delay_Summary.R, wrote the Simulation.R, Test.R, and the plot]
- **[Tony]:** [Finished Delay_Summary.R, and wwrote the Delay_Relationships.R]

### Usage of AI:

We used AI to improve the quality of information displayed in the plot, and understand the Shapiro-Wilk test.


## 6. Expected Outcome

The project provides a framework for understanding where and when RIPTA bus delays occur and how they change throughout a trip.

By comparing historical on-time performance with simulated schedule adjustments, we can evaluate whether adding strategically selected schedule buffers may improve bus reliability.

The simulation results are exploratory and should be interpreted as estimates based on the available simulated data, rather than verified changes in actual RIPTA operations.
