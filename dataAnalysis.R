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
# summary(crashData)
# summary(weatherData)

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
# summary(combinedData)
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

# Analysis

# Table 1: Daily crash counts on rainy vs. dry days
rainSummary <- dailyData %>%
  # one group for rainy days, one group for dry days
  group_by(rain_condition) %>%
  # statistics for the number of crashes per day in each group
  summarise(
    # number of days in the group
    days = n(),
    # average crashes per day
    mean = mean(crash_count),
    median = median(crash_count),
    sd = sd(crash_count),
    min = min(crash_count),
    max = max(crash_count)
  )

rainSummaryTable <- rainSummary %>%
  kable(
    # title
    caption = "Daily Injury Crashes in San Francisco on Dry and Rainy Days, 2005 to 2025",
    # round to 2 decimals
    digits = 2,
    # readable column names
    col.names = c("Weather", "Days", "Mean", "Median", "Standard Deviation", "Minimum", "Maximum"),
    # left align the first column, center the other 6
    align = c("l", rep("c", 6))
  ) %>%
  kable_styling(
    # striped rows and less spacing
    bootstrap_options = c("striped", "condensed"),
    # not stretched across the page
    full_width = FALSE
  )

print(rainSummaryTable)

# Figure 1: Daily crash counts on rainy vs. dry days
ggplot(
  data = dailyData,
  # weather on x axis, crashes on y axis
  mapping = aes(x = rain_condition, y = crash_count)
) +
  # one box per group
  geom_boxplot() +
  labs(
    title = "Daily Injury Crashes on Dry and Rainy Days",
    x = "Weather That Day",
    y = "Number of Injury Crashes"
  ) +
  # white background
  theme_bw()

# Split rainy days into 3 equally sized groups by amount of rain
# (1 = lightest third, 2 = middle third, 3 = heaviest third)
rainLevels <- dailyData %>%
  # keep only rainy days
  filter(rain_condition == "Rainy") %>%
  # ntile() sorts the days by rain amount and splits them into 3 equal groups
  mutate(rain_level = ntile(x = PRCP, n = 3)) %>%
  # one group per rain level
  group_by(rain_level) %>%
  summarise(
    days = n(),
    min_rain = min(PRCP),
    max_rain = max(PRCP),
    mean_crashes = mean(crash_count)
  )

# Average crashes on dry days
# pulls the mean from the Dry row of Table 1
dryMean <- rainSummary$mean[rainSummary$rain_condition == "Dry"]

# Figure 2: Average daily crashes for each rain level, compared with dry days
ggplot(
  data = rainLevels,
  # rain level on x axis (factor() treats 1, 2, 3 as groups), average crashes on y axis
  mapping = aes(x = factor(rain_level), y = mean_crashes)
) +
  # bar heights come straight from mean_crashes
  geom_bar(stat = "identity") +
  # dotted line at the dry day average
  geom_hline(yintercept = dryMean, linetype = "dotted") +
  # title and axis labels
  labs(
    title = "Average Daily Injury Crashes by Amount of Rain",
    x = "Rain Level (1 = Lightest, 3 = Heaviest)",
    y = "Average Number of Injury Crashes"
  ) +
  # white background
  theme_bw()
