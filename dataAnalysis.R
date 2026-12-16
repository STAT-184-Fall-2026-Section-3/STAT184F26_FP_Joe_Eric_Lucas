# Style guide: Tidyverse Style Guide (https://style.tidyverse.org/)

# Load packages
library(tidyverse)
library(knitr)
library(kableExtra)
library(janitor)
# tabyl() and adorn functions for the severity table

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
    col.names = c("Weather", "Days", "Mean", "Median", 
                  "Standard Deviation", "Minimum", "Maximum"),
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

# Rain intensity: Dry, Low, Med, High
# split rainy days into 3 equally sized groups by amount of rain, and dry stays
dailyData <- dailyData %>%
  mutate(
    # rain amount on rainy days only
    rainy_amount = if_else(PRCP > 0, PRCP, NA),
    # ntile() sorts rainy days by rain amount and splits them into 3 equal groups
    rain_level = ntile(x = rainy_amount, n = 3),
    # turn the group numbers into labels
    rain_intensity = if_else(
      PRCP == 0, "Dry",
      if_else(rain_level == 1, "Low",
        if_else(rain_level == 2, "Med", "High")
      )
    ),
    # put the labels in order from no rain to the most rain
    rain_intensity = factor(rain_intensity, levels = c("Dry", "Low", "Med", "High"))
  )

# Table 2: Daily crash counts by rain intensity
intensitySummary <- dailyData %>%
  # skip the days with no rain measurement
  filter(!is.na(rain_intensity)) %>%
  # one group for each intensity
  group_by(rain_intensity) %>%
  summarise(
    days = n(),
    min_rain = min(PRCP),
    max_rain = max(PRCP),
    # average crashes per day
    mean = mean(crash_count),
    median = median(crash_count),
    sd = sd(crash_count)
  )

intensityTable <- intensitySummary %>%
  kable(
    # title
    caption = "Daily Injury Crashes in San Francisco by Rain Intensity, 2005 to 2025",
    # round to 2 decimals
    digits = 2,
    # column names
    col.names = c("Rain Intensity", "Days", "Least Rain (in)", "Most Rain (in)", 
                  "Mean", "Median", "Standard Deviation"),
    # left align the first column, center the other 6
    align = c("l", rep("c", 6))
  ) %>%
  kable_styling(
    # striped rows and less spacing
    bootstrap_options = c("striped", "condensed"),
    # not stretched across the page
    full_width = FALSE
  )

print(intensityTable)

# Figure 1: Daily crash counts by rain intensity
ggplot(
  data = filter(dailyData, !is.na(rain_intensity)),
  # rain intensity on x axis, crashes per day on y axis
  mapping = aes(x = rain_intensity, y = crash_count)
) +
  # one dot per day, with jitter so the dots don't stack on top of each other
  geom_jitter(
    width = 0.3,
    height = 0,
    alpha = 0.3,
    color = "gray"
  ) +
  geom_boxplot(
    fill = NA,
    outlier.shape = NA
  ) +
  # title and axis labels
  labs(
    title = "Daily Injury Crashes by Rain Intensity",
    x = "Rain Intensity",
    y = "Number of Injury Crashes in a Day"
  ) +
  # white background
  theme_bw()

# Figure 2: Average temperature vs. daily crashes, on rainy and dry days
ggplot(
  data = filter(dailyData, !is.na(average_temp)),
  # temperature on x axis, crashes on y axis, color by rainy or dry
  mapping = aes(x = average_temp, y = crash_count, color = rain_condition)
) +
  # one point per day
  geom_point(alpha = 0.3) +
  # trend line for each group
  geom_smooth(method = "lm", se = TRUE) +
  # colors for dry and rainy
  scale_color_manual(values = c("orange", "blue")) +
  # title, axis labels, and legend title
  labs(
    title = "Average Daily Temperature and Injury Crashes",
    x = "Average Temperature (F)",
    y = "Number of Injury Crashes in a Day",
    color = "Weather"
  ) +
  theme_bw()

# Table 3: Crash severity on rainy vs. dry days
severityTable <- combinedData %>%
  # leave out crashes on days with no weather record
  filter(!is.na(rain_condition)) %>%
  # severity as rows, dry/rainy as columns
  tabyl(collision_severity, rain_condition) %>%
  # add a total row
  adorn_totals(where = "row") %>%
  # percent of each column
  adorn_percentages(denominator = "col") %>%
  # show percents with 2 decimals
  adorn_pct_formatting(digits = 2) %>%
  # put the counts in front of the percents
  adorn_ns(position = "front") %>%
  # label the rows and columns
  adorn_title(
    placement = "combined",
    row_name = "Crash Severity",
    col_name = "Weather"
  )

severityKable <- severityTable %>%
  kable(
    caption = "Severity of Injury Crashes on Dry and Rainy Days, 2005 to 2025",
    # left align the first column, center the other 2
    align = c("l", "c", "c")
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "condensed"),
    full_width = FALSE
  )

print(severityKable)

# Figure 3: Percent of crashes at each severity, on rainy vs. dry days
severityPercents <- combinedData %>%
  # skip crashes on days with no rain measurement
  filter(!is.na(rain_condition)) %>%
  # one group for each weather and severity combination
  group_by(rain_condition, collision_severity) %>%
  # count crashes in each group
  summarise(crashes = n()) %>%
  # percent within dry or rainy
  mutate(percent = crashes / sum(crashes) * 100)

ggplot(
  data = severityPercents,
  # severity on x axis, percent on y axis, color fill by rainy or dry
  mapping = aes(x = collision_severity, y = percent, fill = rain_condition)
) +
  geom_bar(stat = "identity", position = "dodge") +
  # colors for dry and rainy
  scale_fill_manual(values = c("orange", "blue")) +
  # title, axis labels, and legend title
  labs(
    title = "Severity of Injury Crashes on Dry and Rainy Days",
    x = "Crash Severity",
    y = "Percent of Crashes",
    fill = "Weather"
  ) +
  theme_bw()
