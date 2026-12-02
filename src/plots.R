# Load packages
library(jsonlite)
library(dplyr)
library(tidyr)
library(ggplot2)

# Read JSON data
data <- fromJSON("data/raw/hyrox_detailed_final.json")

# Convert finish time to seconds
time_to_seconds <- function(x) {
  parts <- strsplit(x, ":")[[1]]

  as.numeric(parts[1]) * 3600 +
    as.numeric(parts[2]) * 60 +
    as.numeric(parts[3])
}

# Example
time_to_seconds("00:53:43")
# 3223 seconds

data$total_time_seconds <- sapply(
  data$total_time,
  time_to_seconds
)

# Descriptive statistics
mean(data$total_time_seconds, na.rm = TRUE)

median(data$total_time_seconds, na.rm = TRUE)

sd(data$total_time_seconds, na.rm = TRUE)

min(data$total_time_seconds, na.rm = TRUE)

max(data$total_time_seconds, na.rm = TRUE)

#From seconds to minuten
data$total_time_minutes <- data$total_time_seconds / 60

mean(data$total_time_minutes)
min(data$total_time_minutes)
max(data$total_time_minutes)

#Removing outlier
data <- data %>%
  filter(total_time_minutes < 659.15)

max(data$total_time_minutes)

#Histogram of total finish time in minutes

library(ggplot2)

ggplot(data, aes(x = total_time_minutes)) +
  geom_histogram(
    bins = 30,
    fill = "yellow",
    color = "black"
  ) +
  labs(
    title = "Distribution of Total HYROX Finish Times",
    x = "Total finish time (minutes)",
    y = "Number of athletes"
  ) +
  theme_minimal()

#Boxplot of total finish time by gender
ggplot(data, aes(x = gender_athlete, y = total_time_minutes, fill = gender_athlete)) +
  geom_boxplot() +
  labs(title = "Boxplot of HYROX Finish Time by Gender",
    x = "Gender",
    y = "Total finish time (minutes)"
  ) +  theme_minimal()

#Boxplot of total finish time by age group
unique(data$age_group)
ggplot(data, aes(x = age_group, y = total_time_minutes, fill = age_group)) +
  geom_boxplot() +
  labs(title = "Boxplot of HYROX Finish Time by Age Group",
    x = "Age Group",
    y = "Total finish time (minutes)"
  ) +  theme_minimal()