# Load packages
library(jsonlite)
library(dplyr)
library(tidyr)
library(ggplot2)

# Read CSV data
data <- read.csv("data/processed/hyrox_cleaned.csv")

#From seconds to minuten
data$total_time_minutes <- data$total_time/ 60

mean(data$total_time_minutes)
min(data$total_time_minutes)
max(data$total_time_minutes)

#Removing outlier
data <- data %>%
  filter(total_time_minutes < 659.15)

max(data$total_time_minutes)

#Histogram of total finish time in minutes
hist_plot <- ggplot(data, aes(x = total_time_minutes)) +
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
box_gender_plot <- ggplot(data, aes(x = gender_athlete, y = total_time_minutes, fill = gender_athlete)) +
  geom_boxplot() +
  labs(title = "Boxplot of HYROX Finish Time by Gender",
    x = "Gender",
    y = "Total finish time (minutes)"
  ) +  theme_minimal()

#Boxplot of total finish time by age group
unique(data$age_group)
box_age_plot <- ggplot(data, aes(x = age_group, y = total_time_minutes, fill = age_group)) +
  geom_boxplot() +
  labs(title = "Boxplot of HYROX Finish Time by Age Group",
    x = "Age Group",
    y = "Total finish time (minutes)"
  ) +  theme_minimal()


#Saving these plots
ggsave("outputs/plots/hyrox_histogram.png", hist_plot, width = 7, height = 5, dpi = 300)
ggsave("outputs/plots/hyrox_boxplot_gender.png", box_gender_plot, width = 7, height = 5, dpi = 300)
ggsave("outputs/plots/hyrox_boxplot_age.png", box_age_plot, width = 7, height = 5, dpi = 300)

# Descriptive statistics of our dataset
descriptives <- data %>%
  select(where(is.numeric)) %>%
  pivot_longer(cols = everything(), 
               names_to = "Variable", 
               values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N = sum(!is.na(Value)),
    Missing = sum(is.na(Value)),
    Min = min(Value, na.rm = TRUE),
    Max = max(Value, na.rm = TRUE),
    Mean = mean(Value, na.rm = TRUE),
    Median = median(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

write.csv(descriptives, "outputs/tables/hyrox_descriptive.csv", 
          row.names = FALSE)

#Table with statistics for all stations
time_vars <- grep("_time$", names(data), value = TRUE)

stat_tabel <- data %>%
  select(all_of(time_vars)) %>%
  pivot_longer(cols = everything(), names_to = "Station", values_to = "Time") %>%
  group_by(Station) %>%
  summarise(Min= min(Time, na.rm = TRUE),
    Max = max(Time, na.rm = TRUE),
    Mean = mean(Time, na.rm = TRUE),
    Median = median(Time, na.rm = TRUE),
    SD = sd(Time, na.rm = TRUE)
  )

write.csv(stat_tabel, "outputs/tables/hyrox_stats.csv", row.names = FALSE)

#Regression between total run time and total finish time
data$run_time_minutes <- data$Run.Total_time / 60

model_simple <- lm(total_time_minutes ~ run_time_minutes, data = data)
summary(model_simple)

# Scatterplot with regessionline
library(ggplot2)
simple_linear_regression <- ggplot(data, aes(x = run_time_minutes, y = total_time_minutes)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(title = "Simple Regression: Total Finish Time vs Running Time",
       x = "Running Time (minutes)",
       y = "Total Finish Time (minutes)") +
  theme_minimal()

ggsave("outputs/plots/regression_run_vs_total.png", simple_linear_regression, width = 7, height = 5, dpi = 300)

#Multiple regression
tijd_vars <- grep("_time$", names(data), value = TRUE)
tijd_vars <- setdiff(tijd_vars, c("total_time", "total_time_minutes"))

formula_text <- paste("total_time_minutes ~", paste(tijd_vars, collapse = " + "))
model_multi <- lm(as.formula(formula_text), data = data)
summary(model_multi)

coeffs <- coef(model_multi)[-1]  
# [-1] deletes intercept
barplot <- data.frame(Station = names(coeffs), Effect = coeffs)

multiple_regression <- ggplot(barplot, aes(x = reorder(Station, Effect), y = Effect)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Regression Coefficient per Station",
       x = "Station",
       y = "Effect on Total Finish Time (min)") +
  theme_minimal()

ggsave("outputs/plots/multiple_regression.png", multiple_regression, width = 7, height = 5, dpi = 300)

#Workout specific per age group
library(tidyr)
library(ggplot2)

# Selecteer alle tijdsvariabelen
tijd_vars <- grep("_time$", names(data), value = TRUE)

# Maak long format (voor boxplots/violinplots)
data_long <- pivot_longer(
  data,
  cols = all_of(tijd_vars),
  names_to = "Station",
  values_to = "Time"
)

workout_by_age <- library(ggplot2)
library(tidyr)

# Dezelfde long format code als eerder
tijd_vars <- grep("_time$", names(data), value = TRUE)
data_long <- tidyr::pivot_longer(
  data,
  cols = all_of(tijd_vars),
  names_to = "Station",
  values_to = "Time"
)

# Verbeterde boxplot per age_group
ggplot(data_long, aes(x = age_group, y = Time, fill = age_group)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1) +
  facet_wrap(~ Station, scales = "free_y", ncol = 3) +
  labs(
    title = "Station Performance per Age Group",
    x = "Age Group",
    y = "Station Time (s)"
  ) +
  theme_minimal(base_size = 11) +   
# Kleinere basis-font
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8), 
# Schuine, kleine x-as labels
    axis.text.y = element_text(size = 8),                        
# Kleine y-as labels
    strip.text = element_text(size = 9),                         
# Kleine facet-titel
    legend.position = "bottom",                                  
# Legenda onderin
    plot.title = element_text(size = 12, face = "bold"),         
# Kleinere en vettere titel
    plot.margin = margin(5, 10, 5, 10)                           
# Extra marge
  )


ggsave("outputs/plots/workouts_by_agegroup.png", workout_by_age, width = 7, height = 5, dpi = 300)

workout_by_gender <- ggplot(data_long, aes(x = gender_athlete, y = Time, fill = gender_athlete)) +
  geom_boxplot(alpha = 0.7, outlier.size = 1) +
  facet_wrap(~ Station, scales = "free_y", ncol = 3) +
  labs(
    title = "Station Performance per Gender",
    x = "Gender",
    y = "Station Time (s)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 0, size = 8),
    axis.text.y = element_text(size = 8),
    strip.text = element_text(size = 9),
    legend.position = "bottom",
    plot.title = element_text(size = 12, face = "bold"),
    plot.margin = margin(5, 10, 5, 10)
  )

ggsave("outputs/plots/workouts_by_gender.png", workout_by_gender, width = 7, height = 5, dpi = 300)

