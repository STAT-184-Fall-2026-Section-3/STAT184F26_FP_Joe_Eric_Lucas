
# Load packages
library(tidyverse)
library(knitr)
library(kableExtra)

# Load datasets
crashData <- read_csv("Traffic_Crashes_Resulting_in_Injury_Parties_Involved.csv")
weatherData <- read_csv("weather.csv")

# Select relevant columns from the traffic crash dataset
crashData <- crashData %>%
  select(
    case_id_pkey,
    collision_date,
    collision_time,
    accident_year,
    month,
    day_of_week,
    weather_1,
    weather_2,
    road_surface,
    lighting,
    collision_severity,
    type_of_collision,
    number_killed,
    number_injured,
    analysis_neighborhood
  )

# Select relevant columns from the weather dataset
weatherData <- weatherData %>%
  select(
    DATE,
    PRCP,
    TMAX,
    TMIN
  )
# Inspect the datasets
head(crashData)
head(weatherData)

# Examine the structure
str(crashData)
str(weatherData)

# Summary statistics
summary(crashData)
summary(weatherData)

# Check missing values
colSums(is.na(crashData))
colSums(is.na(weatherData))

# Standardize date formats
crashData <- crashData %>%
  mutate(collision_date = as.Date(
    collision_date, format = "%Y %b %d"
  ))

weatherData <- weatherData %>%
  mutate(DATE = as.Date(DATE))

# Check date ranges
range(crashData$collision_date)
range(weatherData$DATE)

# Keep observations within the same date range
crashData <- crashData %>%
  filter(
    collision_date >= as.Date("2005-01-01"),
    collision_date <= as.Date("2025-12-31")
  )

weatherData <- weatherData %>%
  filter(
    DATE >= as.Date("2005-01-01"),
    DATE <= as.Date("2025-12-31")
  )

# Check missing values
colSums(is.na(crashData))
colSums(is.na(weatherData))

# Remove records with missing crash IDs
crashData <- crashData %>%
  filter(!is.na(case_id_pkey))

# Keep one record per crash
uniqueCrashData <- crashData %>%
  distinct(case_id_pkey, .keep_all = TRUE)

# Compare the number of records
nrow(crashData)
nrow(uniqueCrashData)

# Combine crash and weather datasets
combinedData <- uniqueCrashData %>%
  left_join(
    weatherData,
    by = c("collision_date" = "DATE")
  )

# Inspect the combined dataset
head(combinedData)
summary(combinedData)
colSums(is.na(combinedData))

# Calculate the number of crashes per day
dailyCrashes <- uniqueCrashData %>%
  group_by(collision_date) %>%
  summarise(crash_count = n())

# Combine daily crash counts with weather data
dailyData <- weatherData %>%
  left_join(
    dailyCrashes,
    by = c("DATE" = "collision_date")
  ) %>%
  mutate(crash_count = replace_na(crash_count, 0))

# Create new variables for daily analysis
dailyData <- dailyData %>%
  mutate(
    average_temp = (TMAX + TMIN) / 2,
    rain_condition = if_else(PRCP > 0, "Rainy", "Dry")
  )

# Create new variables for crash-level analysis
combinedData <- combinedData %>%
  mutate(
    average_temp = (TMAX + TMIN) / 2,
    rain_condition = if_else(PRCP > 0, "Rainy", "Dry")
  )
