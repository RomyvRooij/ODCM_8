#install.packages("here")

library(jsonlite)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(here)

# Load raw merged dataset
data_raw <- fromJSON(
  here("data", "processed", "hyrox_detailed_final.json"),
  simplifyVector = FALSE
)

#helper function: replace null with na
null_to_na <- function(x) {
  if (is.null(x)) NA else x
}

#Extract the general athlete and event information
data_base <- map_dfr(data_raw, function(x) {
  
  x$detail_data <- NULL
  
  # Replace NULL values in all remaining fields
  x <- map(x, null_to_na)
  
  as_tibble(x)
})

#Extract the judging information
data_judging <- map_dfr(data_raw, function(x) {
  
  judging <- x$detail_data$judging
  
  # Replace NULL values in judging fields
  judging <- map(judging, null_to_na)
  
  as_tibble(judging)
  
})

data_judging <- data_judging %>%
  rename_with(~ paste0("judging_", .x))

#Extract the workout information
data_workout <- map_dfr(data_raw, function(x) {
  
  workout <- x$detail_data$workout_summary
  
  map2_dfc(
    workout,
    names(workout),
    function(station, station_name) {
      
      # Handle a potentially missing station
      if (is.null(station)) {
        station <- list()
      }
      
      # Extract time and place, replacing NULL with NA
      station_time <- null_to_na(station$time)
      station_place <- null_to_na(station$place)
      
      # Create the two columns
      station_name <- make.names(station_name)
      
      tibble(
        !!paste0(station_name, "_time") := station_time,
        !!paste0(station_name, "_place") := station_place
      )
    }
  )
  
})

#combine everything
data_flat <- bind_cols(
  data_base,
  data_judging,
  data_workout
)

#Inspect missing values
missing_summary <- data_flat %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing"
  ) %>%
  arrange(desc(missing))

missing_summary

#remove empty columns and personal link
data_flat <- data_flat %>%
  select(
    -any_of(c(
      "personal_link",
      "Roxzone.Time_place",
      "judging_disqual_reason",
      "judging_info"
    ))
  )

#check for fields with dashes instead of na
dash_summary <- data_flat %>%
  summarise(
    across(
      everything(),
      ~ sum(
        as.character(.x) %in% c("–", "-", "—"),
        na.rm = TRUE
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "dash_values"
  ) %>%
  filter(dash_values > 0) %>%
  arrange(desc(dash_values))

dash_summary

#replace dashes with na
data_flat <- data_flat %>%
  mutate(
    across(
      where(is.character),
      ~ na_if(.x, "–")
    )
  )

#verify replacement
dash_check <- data_flat %>%
  summarise(
    across(
      everything(),
      ~ sum(
        as.character(.x) %in% c("–", "-", "—"),
        na.rm = TRUE
      )
    )
  )

sum(dash_check)

#correct single missing nationality manually
data_flat <- data_flat %>%
  mutate(
    nationality_athlete = if_else(
      record_id == "e40a89d9-fe39-41af-ae52-e1b4087264b7",
      "TTO",
      nationality_athlete
    )
  )

#convert time columns to seconds
time_columns <- names(data_flat)[
  grepl("_time$", names(data_flat))
]

time_to_seconds <- function(x) {
  as.numeric(lubridate::hms(x))
}
data_flat <- data_flat %>%
  mutate(
    across(
      all_of(time_columns),
      time_to_seconds
    )
  )

#verify conversion
glimpse(data_flat)

data_flat %>%
  select(
    total_time,
    X1000m.SkiErg_time,
    X50m.Sled.Push_time,
    Roxzone.Time_time
  ) %>%
  head(10)

data_flat %>%
  summarise(
    across(
      all_of(time_columns),
      ~ sum(is.na(.x))
    )
  )

#Fix variable types
data_flat <- data_flat %>%
  mutate(
    city_of_event = as.factor(city_of_event),
    hyrox_type = as.factor(hyrox_type),
    gender_athlete = as.factor(gender_athlete),
    nationality_athlete = as.factor(nationality_athlete)
  )
age_levels <- c(
  "16-24",
  "25-29",
  "30-34",
  "35-39",
  "40-44",
  "45-49",
  "50-54",
  "55-59",
  "60-64",
  "65-69",
  "70-74",
  "75-79"
)

data_flat <- data_flat %>%
  mutate(
    age_group = factor(
      age_group,
      levels = age_levels,
      ordered = TRUE
    )
  )
data_flat <- data_flat %>%
  mutate(
    scraped_at = as.POSIXct(
      scraped_at,
      format = "%Y-%m-%dT%H:%M:%OS",
      tz = "UTC"
    )
  )
#Validation checks
# Check duplicate record IDs
sum(duplicated(data_flat$record_id))

# Check whether any IDs are missing
sum(is.na(data_flat$record_id))

# Check total number of unique IDs
n_distinct(data_flat$record_id)

# Categories and their frequencies
data_flat %>%
  count(city_of_event, sort = TRUE)

data_flat %>%
  count(hyrox_type, sort = TRUE)

data_flat %>%
  count(gender_athlete, sort = TRUE)

print(data_flat %>%
  count(nationality_athlete, sort = TRUE), n = 101)

data_flat %>%
  count(age_group, sort = FALSE)

#Correct countries entered as HYROX
data_flat <- data_flat %>%
  mutate(
    nationality_athlete = case_when(
      record_id %in% "c8440854-db39-4001-b20d-c36f6f04eb95" ~ "TPE",
      record_id %in% "uae719e7e-297c-4388-aca6-b215368411e8" ~ NA_character_,
      nationality_athlete == "HYROX" ~ "RUS",
      TRUE ~ nationality_athlete
    )
  )
#check placement variables
placement_columns <- grep(
  "_place$",
  names(data_flat),
  value = TRUE
)

data_flat %>%
  select(record_id, all_of(placement_columns)) %>%
  pivot_longer(
    cols = all_of(placement_columns),
    names_to = "split",
    values_to = "placement"
  ) %>%
  filter(
    !is.na(placement),
    placement <= 0 | placement != floor(placement)
  )

data_flat %>%
  summarise(
    across(
      all_of(placement_columns),
      ~ max(.x, na.rm = TRUE)
    )
  )

# Exclude Roxzone, where no placement is expected
placement_columns <- placement_columns[
  !grepl("Roxzone", placement_columns)
]


#check time variables
time_summary <- map_dfr(time_columns, function(variable) {
  
  x <- data_flat[[variable]]
  
  tibble(
    variable = variable,
    n = sum(!is.na(x)),
    missing = sum(is.na(x)),
    minimum = min(x, na.rm = TRUE),
    q1 = quantile(x, 0.25, na.rm = TRUE),
    median = median(x, na.rm = TRUE),
    mean = mean(x, na.rm = TRUE),
    q3 = quantile(x, 0.75, na.rm = TRUE),
    maximum = max(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    iqr = IQR(x, na.rm = TRUE)
  )
})

time_summary

#set up colums for flagging time inconsistencies
data_flagged <- data_flat %>%
  mutate(
    flag = 0L,
    flag_reason = NA_character_
  )

#flag records with missing times
data_flagged <- data_flagged %>%
  mutate(
    flag = if_else(
      if_any(
        c(
          X1000m.SkiErg_time,
          X50m.Sled.Push_time,
          X50m.Sled.Pull_time,
          X80m.Burpee.Broad.Jump_time,
          X1000m.Row_time,
          X200m.Farmers.Carry_time,
          X100m.Sandbag.Lunges_time,
          Wall.Balls_time,
          Run.Total_time,
          Roxzone.Time_time,
          total_time
        ),
        is.na
      ),
      1L,
      flag
    ),
    flag_reason = if_else(
      flag == 1L,
      "Missing time values",
      flag_reason
    )
  )

#flag records with dicrepencies in the sum of the splits and the total time (10 second threshhold)
data_flagged <- data_flagged %>%
  mutate(
    discrepancy_flag =
      if_all(
        c(
          X1000m.SkiErg_time,
          X50m.Sled.Push_time,
          X50m.Sled.Pull_time,
          X80m.Burpee.Broad.Jump_time,
          X1000m.Row_time,
          X200m.Farmers.Carry_time,
          X100m.Sandbag.Lunges_time,
          Wall.Balls_time,
          Run.Total_time,
          Roxzone.Time_time,
          total_time
        ),
        ~ !is.na(.x)
      ) &
      abs(
        X1000m.SkiErg_time +
          X50m.Sled.Push_time +
          X50m.Sled.Pull_time +
          X80m.Burpee.Broad.Jump_time +
          X1000m.Row_time +
          X200m.Farmers.Carry_time +
          X100m.Sandbag.Lunges_time +
          Wall.Balls_time +
          Run.Total_time +
          Roxzone.Time_time -
          total_time
      ) > 10
  ) %>%
  mutate(
    flag = if_else(discrepancy_flag, 1L, flag),
    flag_reason = if_else(
      discrepancy_flag,
      if_else(
        is.na(flag_reason),
        "Split time discrepancy",
        paste(flag_reason, "Split time discrepancy", sep = "; ")
      ),
      flag_reason
    )
  ) %>%
  select(-discrepancy_flag)

#flag records with extremely high or low split times

iqr_flags <- data_flagged %>%
  filter(flag == 0) %>%
  select(
    record_id, gender_athlete,
    X1000m.SkiErg_time,
    X50m.Sled.Push_time,
    X50m.Sled.Pull_time,
    X80m.Burpee.Broad.Jump_time,
    X1000m.Row_time,
    X200m.Farmers.Carry_time,
    X100m.Sandbag.Lunges_time,
    Wall.Balls_time,
    Run.Total_time,
    Roxzone.Time_time
  ) %>%
  pivot_longer(
    cols = -c(record_id, gender_athlete),
    names_to = "split",
    values_to = "time"
  ) %>%
  filter(!is.na(time), time > 0) %>%
  group_by(gender_athlete, split) %>%
  mutate(
    lower_limit = quantile(time, 0.25) - 1.8 * IQR(time),
    upper_limit = quantile(time, 0.75) + 30 * IQR(time),
    violation = case_when(
      time < lower_limit ~ "Lower",
      time > upper_limit ~ "Upper",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup() %>%
  filter(!is.na(violation))

iqr_flags <- iqr_flags %>%
  group_by(record_id) %>%
  summarise(
    iqr_reason = paste(
      paste0(split, " (", violation, ")"),
      collapse = "; "
    ),
    .groups = "drop"
  )

data_flagged <- data_flagged %>%
  left_join(iqr_flags, by = "record_id") %>%
  mutate(
    flag = if_else(!is.na(iqr_reason), 1L, flag),
    flag_reason = if_else(
      !is.na(iqr_reason),
      paste0("IQR outlier: ", iqr_reason),
      flag_reason
    )
  ) %>%
  select(-iqr_reason)

#Export data as csv and JSON
write.csv(
  data_flagged,
  here("data", "processed", "hyrox_cleaned.csv"),
  row.names = FALSE,
  na = ""
)

write_json(
  data_flagged,
  here("data", "processed", "hyrox_cleaned.json"),
  pretty = TRUE,
  auto_unbox = TRUE,
  na = "null"
)

#make a long dataset with one row per bonus or penalty (this was bundled in one column, this new dataset offers it with one row per bonus or penalty)
data_judging <- data_flagged %>%
  select(record_id, bonus = judging_bonus, penalty = judging_penalty) %>%
  pivot_longer(-record_id, names_to = "type", values_to = "value") %>%
  filter(!is.na(value)) %>%
  separate_rows(value, sep = ", ") %>%
  extract(value, c("label", "seconds"), "^(.*) \\((.*)s\\)$", remove = FALSE, convert = TRUE) %>%
  mutate(seconds = coalesce(seconds, as.numeric(lubridate::hms(value, quiet = TRUE)))) %>%
  select(-value)

#export the judging data
write.csv(data_judging, here("data", "processed", "hyrox_judging.csv"), row.names = FALSE, na = "")