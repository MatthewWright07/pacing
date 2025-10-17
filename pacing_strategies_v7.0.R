# load packages ----------------------------------------------------------------
library(readxl)
library(tidyverse)
library(writexl)
library(lme4)
library(ggthemes)
library(lspline)
library(grateful)


# set working directory --------------------------------------------------------
setwd("~/Desktop")

# load data --------------------------------------------------------------------
participant_info <- read_excel("data.xlsx", sheet = "participant_info")
enviro_cond <- read_excel("data.xlsx", sheet = "enviro_cond")
data <- read_excel("data.xlsx", sheet = "gps_raw_data")


# descriptive stats ------------------------------------------------------------

# participant characteristics -----
# function to calculate participant summary stats
summary_stats <- function(data, group_vars) {
  participant_info %>%
    pivot_longer(cols = c(age_years, stature_cm, body_mass_kg), names_to = "variable", values_to = "value") %>%
    group_by(across(all_of(group_vars)), variable) %>%
    summarise(
      n = round(n(), 1),
      mean = round(mean(value, na.rm = TRUE), 1),
      sd = round(sd(value, na.rm = TRUE), 1),
      min = round(min(value, na.rm = TRUE), 1),
      max = round(max(value, na.rm = TRUE), 1),
      .groups = "drop"
    ) %>%
    mutate(variable = factor(variable, levels = c("age_years", "stature_cm", "body_mass_kg"))) %>%
    arrange(across(all_of(group_vars)), variable)
}

# overall summary (without squad grouping)
overall_characteristics <- participant_info %>%
  summary_stats(group_vars = character(0)) %>% 
  mutate(squad = "All")

# squad-level summary
squad_characteristics <- participant_info %>%
  summary_stats(group_vars = "squad")

# combine summaries
parcharacteristics <- bind_rows(overall_characteristics, squad_characteristics) %>%
  select(variable, squad, n, mean, sd, min, max)

# view and export
View(parcharacteristics)
write_xlsx(list("Participant Characteristics" = parcharacteristics), "study_2_results.xlsx")


# count of player positions -----
position_counts <- participant_info %>%
  count(position, name = "count")

# view and export
View(position_counts)
write_xlsx(list("Participant Characteristics" = parcharacteristics,
                "Position Counts" = position_counts), "study_2_results.xlsx")


# environmental conditions ----
enviro_summary <- enviro_cond %>%
  select(-player_id, -test, -wind_direction) %>%  # exclude player_id to avoid type mismatch
  mutate(wind_speed_km_hr = wind_speed_mph * 1.60934) %>%  # convert wind speed from mph to kmh
  select(-wind_speed_mph) %>%  # drop original mph column
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarise(
    n = n(),
    mean = round(mean(value, na.rm = TRUE), 1),
    sd = round(sd(value, na.rm = TRUE), 1),
    min = round(min(value, na.rm = TRUE), 1),
    max = round(max(value, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(variable = factor(variable, levels = c("temp_c", "humidity_percent", "pressure_mbar", "wind_speed_km_hr"))) %>%
  arrange(variable)

# view and export
View(enviro_summary)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary
  ),
  "study_2_results.xlsx"
)


# gps quality ----
gps_quality <- data %>%
  select(`Positional Quality (%)`, HDOP, `#Sats`) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(variable, levels = c("Positional Quality (%)", "HDOP", "#Sats"))) %>%
  group_by(variable) %>%
  summarise(
    mean = round(mean(value, na.rm = TRUE), 2),
    sd = round(sd(value, na.rm = TRUE), 2),
    min = round(min(value, na.rm = TRUE), 2),
    max = round(max(value, na.rm = TRUE), 2)
  )
    
# view and export
View(gps_quality)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality
  ),
  "study_2_results.xlsx"
)


# differences in total distance between tests ----
test_total_distance <- data %>%
  group_by(player_id, test) %>%
  summarise(total_distance_m = max(Odometer, na.rm = TRUE)) %>%
  ungroup()

# summarise total distance by test across all players
total_distance_summary <- test_total_distance %>%
  group_by(test) %>%
  summarise(
    mean = round(mean(total_distance_m, na.rm = TRUE), 2),
    sd   = round(sd(total_distance_m, na.rm = TRUE), 2),
    min  = round(min(total_distance_m, na.rm = TRUE), 2),
    max  = round(max(total_distance_m, na.rm = TRUE), 2)
  )

# reshape to wide format one row per player
total_distance_wide <- test_total_distance %>%
  pivot_wider(names_from = test, values_from = total_distance_m)

# calculate the mean difference between 1800mTT % 6minDT
mean_diff_summary <- total_distance_wide %>%
  mutate(diff = `1800mTT` - `6minDT`) %>%
  summarise(
    mean = round(mean(diff, na.rm = TRUE), 2),
    sd = round(sd(diff, na.rm = TRUE), 2),
    min = round(min(diff, na.rm = TRUE), 2),
    max = round(max(diff, na.rm = TRUE), 2)
  ) %>%
  mutate(var = "deviation")

# rename test to var in total_distance_summary
total_distance_summary <- total_distance_summary %>%
  rename(var = test)

# bind df's
total_distance_summary <- bind_rows(total_distance_summary, mean_diff_summary) %>%
  select(var, mean, sd, min, max)  # Ensure consistent column order

# view and export
View(total_distance_summary)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary
  ),
  "study_2_results.xlsx"
)


# Let's add  few things for exploring different method to calculate MAS from instantaneous velocity --------------------------------------------------------------------
data <- data %>% 
  group_by(player_id, test) %>% 
  mutate(total_dist = max(Odometer), # total distance as captured by the gps
         time = max(Seconds), # time in seconds
         velocity_total_dist = total_dist/time*3.6, # mas from gps output (distance and time)
         velocity_mean_raw = mean(Velocity), # mas from gps output (instantaneous velocity)
         velocity_mean_roll = roll::roll_mean(Velocity,10))  %>% # mas from gps output (instantaneous rolling mean velocity)
  ungroup() %>%  
  glimpse()

# create a data summary of the different methods --------------------------------------------------------------------
data_summary <- data %>% 
  group_by(player_id, test) %>% # group for player id and test
  summarise(total_dist = round(first(total_dist),0), # total distance
            velocity_total_dist = round(first(velocity_total_dist),2), # mas from gps output (distance and time)
            velocity_mean_raw = round(mean(velocity_mean_raw),2), # mas from gps output (instantaneous velocity)
            velocity_mean_roll = round(mean(velocity_mean_roll, na.rm = T),2))  # mas from gps output (instantaneous rolling mean velocity)

# view and export
View(data_summary)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary
  ),
  "study_2_results.xlsx"
)

## ---------------------- Selecting velocity ---------------------- ##
# with my previous experience I preferred to use rolling mean average over 10 data points (i.e., 1 second). 
# Below we can explore whether the different approaches show any differences in the final outcome. 

# reshape into a long dataframe --------------------------------------------------------------------
data_summary_long <- data_summary %>%
  pivot_longer(cols = starts_with("velocity"),
               names_to = "metric",
               values_to = "value")

# visualize the results across all different analysis approaches --------------------------------------------------------------------
ggplot(data_summary_long, aes(x = metric, y = value, group = test, color = test)) +
  geom_line(aes(linetype = test), position = position_dodge(width = 0.3), size = 1) +
  geom_point(position = position_dodge(width = 0.3), size = 2) +
  scale_y_continuous(limits = c(12,19), breaks = seq(13,18,1)) +
  geom_text(
    data = data_summary_long %>% filter(test == "1800mTT"), 
    aes(y = 12.5, label = round(value, 2)), 
    vjust = 0, 
    size = 3, 
    fontface = "bold"
  ) + 
  geom_text(
    data = data_summary_long %>% filter(test == "6minDT"), 
    aes(y = 18.5, label = round(value, 2)), 
    vjust = 0, 
    size = 3, 
    fontface = "bold"
  ) +  
  facet_wrap(~ player_id, scales = "free_y") +
  labs(x = "Metric", y = "Value", title = "Comparison of Metrics by Player and Test") +
  theme_clean() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.background = element_rect(fill = "grey50", colour = "grey25"),
        strip.text = element_text(face = 2))

# export plot
ggsave("MAS Calc Comparison.png", bg = 'white')

# The results appear consistent across all approaches. Again, it would be interesting to obtain the distance 
# recorded manually from the 6minDT and compare with the GPS. Further, the results from the instantaneous velocity
# confirm the previous points regarding GPS distances.

## ---------------------- Percentage Completion ---------------------- ##
# Calculate 10% completion stages for each player's test
# Create a new column to capture the percentage completion groups
data <- data %>%
  group_by(player_id, test) %>%
  mutate(
    test_duration = max(Seconds),  # Total duration of the test for the player
    percent_completion = (Seconds / test_duration) * 100,  # Percent completion
    interval_group = cut(
      percent_completion,
      breaks = seq(0, 100, by = 10),  # Breaks for exact intervals
      labels = paste0(seq(10, 100, by = 10), "%"),  # Match labels to breaks
      right = FALSE,  # Include lower bound in the interval
      include.lowest = TRUE  # Ensure 0.0 seconds is included in the first interval
    )
  ) %>%
  ungroup()

# summarize mean and sd of velocity for each 10% interval group for all tests
df_velocity_summary_group <- data %>%
  group_by(test, interval_group) %>%
  summarize(
    mean_velocity = round(mean(velocity_mean_roll, na.rm = TRUE), 2),
    sd_velocity = round(sd(velocity_mean_roll, na.rm = TRUE), 2),
    .groups = "drop"
  )

# identify peak mean velocity for each test and mutate peak_velocity_stage col
df_velocity_summary_group <- df_velocity_summary_group %>%
  group_by(test) %>%
  mutate(
    peak_velocity_stage = if_else(
      mean_velocity == max(mean_velocity, na.rm = TRUE),
      paste0(as.character(interval_group), " stage"),
      NA_character_
    )
  ) %>%
  ungroup()

# view and export
View(df_velocity_summary_group)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group
  ),
  "study_2_results.xlsx"
)

# Summarize mean velocity for each 10% interval group by player
df_velocity_summary <- data %>%
  group_by(player_id, test, interval_group) %>%
  summarize(
    mean_velocity = mean(velocity_mean_roll, na.rm = TRUE),
    .groups = "drop"
  )

# Convert interval_group to numeric for plotting
df_velocity_summary <- df_velocity_summary %>%
  mutate(interval_group_numeric = as.numeric(gsub("%", "", interval_group)))

# ---------------------------------------------------------------- Visualize each test on a group level with trends flexible to the trend (loess - locally estimated scatterplot smoothing)
df_velocity_summary_group %>%
  ggplot(aes(x = interval_group, y = mean_velocity)) +
  
  geom_point(
    data = df_velocity_summary,  # Dataset with individual player data
    aes(x = interval_group, y = mean_velocity, group = player_id),  # Map individual velocity
    shape = 21, size = 2, colour = "grey50", fill = "grey80", alpha = 0.3
  ) +
  geom_line(aes(group = 1), size = 0.6, colour = "grey25") +
  geom_point(shape = 21, size = 3.2, colour = "grey25", fill = "#6CA0DC") +
  scale_y_continuous(limits = c(10, 22), breaks = seq(12, 20, 1)) +
  geom_text(
    aes(x = interval_group, y = 21.5, label = round(mean_velocity, 1), angle = 0),  # Place labels at minimum y-value (11)
    vjust = 0,  
    size = 6,
    colour = "grey25",
    fontface = "bold"
  ) +  
  facet_wrap(~ test, ncol = 4) +
  
  theme_classic() +
  labs(x = "Interval (%)", y = expression(bold("Mean Velocity (km·h"^-1*")")), title = "") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), 
        axis.title.x = element_text(size = 20, face = "bold"),
        axis.title.y = element_text(size = 20, face = "bold"),
        axis.text = element_text(size = 16,),
        strip.background = element_rect(fill = "grey80"), 
        strip.text = element_text(size = 16, face = "bold"))

# export plot
ggsave("Pacing By Interval.png", bg = 'white')

# ---------------------------------------------------------------- Visualize the trends only
df_velocity_summary_group %>%
  ggplot(aes(x = interval_group, y = mean_velocity)) +
  
  geom_smooth(
    aes(group = 1),  
    method = "loess",  
    se = FALSE, 
    colour = "#e35a5a",
    size = 0.6,
    linetype = "solid",
    alpha = 0.
  ) +
  facet_wrap(~ test, ncol = 4) +
  
  geom_text(
    aes(
      x = 5, 
      y = 17.2, 
      label = case_when(
        test == "1800mTT" ~ "U-Shape Profile",
        test == "6minDT" ~ "Reverse J-Shape Profile",
        TRUE ~ ""  # Ensures no missing values in other facets
      )
    ),  
    angle = 0,  # This should be outside aes()
    vjust = 0,  
    size = 6,
    colour = "grey25",
    fontface = "bold"
  ) + 
  
  theme_classic() +
  labs(x = "Interval (%)", y = expression(bold("Mean Velocity (km·h"^-1*")")), title = "") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), 
        axis.title.x = element_text(size = 20, face = "bold"),
        axis.title.y = element_text(size = 20, face = "bold"),
        axis.text = element_text(size = 16,), 
        strip.background = element_rect(fill = "grey80"),
        strip.text = element_text(size = 16, face = "bold"))

# export plot
ggsave("Pacing Profiles.png", bg = 'white')


# combined version -------------------------------------------------------------
df_velocity_summary_group %>%
  ggplot(aes(x = interval_group, y = mean_velocity)) +
  # Individual player data (light points)
  geom_point(
    data = df_velocity_summary,
    aes(x = interval_group, y = mean_velocity, group = player_id),
    shape = 21, size = 2, colour = "grey50", fill = "grey80", alpha = 0.3
  ) +
  # Group-level mean points
  geom_point(shape = 21, size = 3.2, colour = "grey25", fill = "#6CA0DC") +
  # LOESS smooth (group average)
  geom_smooth(
    aes(group = 1),
    method = "loess",
    se = FALSE,
    colour = "#e35a5a",
    size = 0.6,
    linetype = "solid"
  ) +
  # Labels for profiles
  geom_text(
    aes(
      x = 5.5,
      y = 19,
      label = case_when(
        test == "1800mTT" ~ "U-Shape Profile",
        test == "6minDT" ~ "Reverse J-Shape Profile",
        TRUE ~ ""
      )
    ),
    vjust = 0,
    size = 6,
    colour = "grey25",
    fontface = "bold"
  ) +
  # Mean velocity labels on top
  geom_text(
    aes(x = interval_group, y = 21.5, label = round(mean_velocity, 1)),
    vjust = 0,
    size = 6,
    colour = "grey25",
    fontface = "bold"
  ) +
  # Facet by test
  facet_wrap(~ test, ncol = 4) +
  # Theme and labels
  theme_classic() +
  labs(x = "Interval (%)", y = expression(bold("Mean Velocity (km·h"^-1*")")), title = "") +
  scale_y_continuous(limits = c(10, 22), breaks = seq(12, 20, 1)) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1), 
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    axis.text = element_text(size = 16),
    strip.background = element_rect(fill = "grey80"), 
    strip.text = element_text(size = 16, face = "bold")
  )

# export plot
ggsave("Combined Pacing Profile and by Interval.png", bg = 'white')


# ---------------------------------------------------------------- Visualize the trends only individual facets (1800mTT)
df_velocity_summary %>%
  filter(test == "1800mTT") %>% 
  ggplot(aes(x = interval_group, y = mean_velocity, group = player_id)) +
  
  # Individual Data Points (lighter background points)
  geom_point(
    data = subset(df_velocity_summary,test =="1800mTT"),  # Dataset with individual player data
    aes(x = interval_group, y = mean_velocity, group = player_id),  
    shape = 21, size = 1.8, colour = "grey50", fill = "grey80", alpha = 0.3
  ) +
  # LOESS Smoothing Curve (individual trends)
  geom_smooth(
    aes(group = player_id),  # Ensures smoothing is applied per individual
    method = "loess",  
    se = FALSE, 
    colour = "#e35a5a",
    size = 0.6,
    linetype = "solid"
  ) +
  # Adjust Y-Axis Limits & Breaks
  scale_y_continuous(limits = c(10, 22), breaks = seq(12, 20, 1)) +
  # Labels on Top
  geom_text(
    aes(x = interval_group, y = 21, label = round(mean_velocity, 1), angle = 0),  
    vjust = 0,  
    size = 6,
    colour = "grey25",
    fontface = "bold"
  ) +  
  # Facet by Player ID (Ensures separate trends for each individual)
  facet_wrap(~ player_id, ncol = 4) +
  # Theme & Labels
  theme_classic() +
  labs(x = "Interval (%)", y = expression(bold("Mean Velocity (km·h"^-1*")")), title = "") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    axis.text = element_text(size = 16,),
    strip.background = element_rect(fill = "grey80"), 
    strip.text = element_text(size = 16, face = "bold")
  )

# export plot
ggsave("1800mTT Pacing Profiles By Player.png", bg = 'white', width = 30, height = 30, units = "in", dpi = 300)

# ---------------------------------------------------------------- Visualize the trends only individual facets (6minDT)
df_velocity_summary %>%
  filter(test == "6minDT") %>% 
  ggplot(aes(x = interval_group, y = mean_velocity, group = player_id)) +
  
  # Individual Data Points (lighter background points)
  geom_point(
    data = subset(df_velocity_summary,test =="6minDT"),  # Dataset with individual player data
    aes(x = interval_group, y = mean_velocity, group = player_id),  
    shape = 21, size = 1.8, colour = "grey50", fill = "grey80", alpha = 0.3
  ) +
  # LOESS Smoothing Curve (individual trends)
  geom_smooth(
    aes(group = player_id),  # Ensures smoothing is applied per individual
    method = "loess",  
    se = FALSE, 
    colour = "#e35a5a",
    size = 0.6,
    linetype = "solid"
  ) +
  # Adjust Y-Axis Limits & Breaks
  scale_y_continuous(limits = c(10, 22), breaks = seq(12, 20, 1)) +
  # Labels on Top
  geom_text(
    aes(x = interval_group, y = 21, label = round(mean_velocity, 1), angle = 0),  
    vjust = 0,  
    size = 6,
    colour = "grey25",
    fontface = "bold"
  ) +  
  # Facet by Player ID (Ensures separate trends for each individual)
  facet_wrap(~ player_id, ncol = 4) +
  # Theme & Labels
  theme_classic() +
  labs(x = "Interval (%)", y = expression(bold("Mean Velocity (km·h"^-1*")")), title = "") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    axis.text = element_text(size = 16,),
    strip.background = element_rect(fill = "grey80"), 
    strip.text = element_text(size = 16, face = "bold")
  )

# export plot
ggsave("6minDT Pacing Profiles By Player.png", bg = 'white', width = 30, height = 30, units = "in", dpi = 300)

# ---------------------------------------------------------------- Visualize the trends individual facets by test
df_velocity_summary %>%
  filter(test %in% c("1800mTT", "6minDT")) %>%
  ggplot(aes(x = interval_group, y = mean_velocity, group = interaction(player_id, test), color = test)) +
  # LOESS Smoothing Curve (individual trends)
  geom_smooth(
    aes(group = interaction(player_id, test), color = test),
    method = "loess",  
    se = FALSE, 
    size = 0.6,
    linetype = "solid"
  ) +
  # Adjust Y-Axis Limits & Breaks
  scale_y_continuous(limits = c(10, 21), breaks = seq(12, 20, 1)) +
  # Labels on Top
  geom_text(
    aes(
      x = interval_group, 
      y = ifelse(test == "1800mTT", 11, 10),  # Set 1800mTT and 6minDT label position
      label = round(mean_velocity, 1), 
      color = test
    ),
    vjust = 0.5,  
    size = 5,
    fontface = "bold"
  ) +  
  # Facet by Player ID
  facet_wrap(~ player_id, ncol = 4) +
  # Theme & Labels
  theme_classic() +
  labs(x = "Interval (%)", y = expression(bold("Mean Velocity (km·h"^-1*")")), color = "Test") +
  scale_color_manual(values = c("1800mTT" = "#1b9e77", "6minDT" = "#d95f02")) +  # Custom colors for differentiation
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 16, face = "plain"),
    axis.text.y = element_text(size = 16, face = "plain"),
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    legend.text = element_text(size = 16, face = "plain"),
    legend.title = element_text(size = 16, face = "bold"),
    strip.background = element_rect(fill = "grey80"), 
    strip.text = element_text(size = 16, face = "bold"),
    legend.position = c(0.9, 0.03),  # Adjust X and Y to fit the bottom right gap
    legend.justification = c(1, 0),   # Align legend bottom-right
  )

# Export plot
ggsave("Pacing Profiles By Player and Test.png", bg = 'white', width = 20, height = 25, units = "in", dpi = 300)

# ---------------------------------------------------------------- Re-scaling the data for 10% change
data <- data %>% 
  mutate(Perc_stan = percent_completion/10) # add column relating to 10% completion


# ---------------------------------------------------------------- Create a column with seconds rounded for each 10 Hz data rows
data <- data %>%
  group_by(player_id, test) %>%
  mutate(Seconds_rounded = ceiling(Seconds),
         velocity_mean_roll_clean = ave(velocity_mean_roll, Seconds_rounded, FUN = mean)
  ) %>%
  ungroup() 

# ---------------------------------------------------------------- Create clean data set (this will be used in the analysis)
data_clean <- data %>% 
  group_by(player_id, test, Seconds_rounded) %>%
  slice_tail(n = 1) %>% 
  ungroup()

# ---------------------------------------------------------------- Summary stats for mean and sd velocities in each interval by test and overall
# by test and phase
desc_summary <- data_clean %>% 
  mutate(Phase = case_when(
  percent_completion >= 0 & percent_completion <= 30 ~ "0–30%",
  percent_completion >= 31 & percent_completion <= 80 ~ "30–80%",
  percent_completion >= 81 & percent_completion <= 100 ~ "80–100%",
  TRUE ~ NA_character_
))
  
desc_summary <- desc_summary %>% 
  filter(Phase != "NA") %>% 
  group_by(test, Phase) %>% 
  summarise(mean = round(mean(velocity_mean_roll_clean, na.rm = T),2),
            sd = round(sd(velocity_mean_roll_clean, na.rm = T),2)) %>% glimpse()

# overall for each phase
overall_summary <- desc_summary %>%
  group_by(Phase) %>%
  summarise(test = "Overall",
            mean = round(mean(mean, na.rm = TRUE), 2),
            sd = round(mean(sd, na.rm = TRUE), 2)) # Taking the mean of SDs as an approximation

# combine by test summary with overall summary
desc_summary <- bind_rows(desc_summary, overall_summary)

desc_summary



# view and export
View(desc_summary)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group,
    "Phase Velocity Summary" = desc_summary
  ),
  "study_2_results.xlsx"
)

## ---------------------- Main model ---------------------- ##
# ---------------------------------------------------------------- Model with fixed splines in 30% and 80%
model_spline <- lmer(velocity_mean_roll_clean ~ lspline(Perc_stan, c(3,8)) * test +
                       (0 + lspline(Perc_stan, c(3,8)) | player_id:test), # lspline in 30% and 80%
                     data = data_clean,
                     control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))) # optimiser not changing model output and may exclude later on

summary(model_spline) # model's summary

# fit stats function
calc_fit_stats <- function(model) {
  # Calculate and round AIC, BIC, log-likelihood, and deviance to 2 decimals
  aic_val <- round(AIC(model), 2)
  bic_val <- round(BIC(model), 2)
  loglik_val <- round(as.numeric(logLik(model)), 2)
  dev_val <- round(deviance(model), 2)
  
  # Create a data frame with the results
  stats_df <- data.frame(
    AIC = aic_val,
    BIC = bic_val,
    logLik = loglik_val,
    Deviance = dev_val
  )
  
  return(stats_df)
}

# pass model through function
fit_stats <- calc_fit_stats(model_spline)


# view and export
view(fit_stats)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group,
    "Phase Velocity Summary" = desc_summary,
    "Main Model Fit Stats" = fit_stats
  ),
  "study_2_results.xlsx"
)

## ---------------------- Comparing between tests ---------------------- ##

fe_values <- fixef(model_spline) # Fixed effect values

fe_values_estimates <- data.frame("Test" = rep(c("1800mTT", "6minDT"),4), # Create data frame with all estimates
           "Estimate" = c(fe_values[1], fe_values[1] + fe_values[5],
                          fe_values[2],fe_values[2] + fe_values[6],
                          fe_values[3],fe_values[3] + fe_values[7],
                          fe_values[4],fe_values[4] + fe_values[8]),
           "Interval" = c("Start","Start","0–30%","0–30%","30–80%","30–80%","80–100%","80–100%"))
                             

# ---------------------------------------------------------------- Model CIs for every slope within test (this will take some time)
fe_cis <- confint(model_spline, parm = c(
                               "(Intercept)",
                               "lspline(Perc_stan, c(3, 8))1",
                               "lspline(Perc_stan, c(3, 8))2",
                               "lspline(Perc_stan, c(3, 8))3",
                               "test6minDT",
                               "lspline(Perc_stan, c(3, 8))1:test6minDT",
                               "lspline(Perc_stan, c(3, 8))2:test6minDT",
                               "lspline(Perc_stan, c(3, 8))3:test6minDT"))

fe_cis_values <- data.frame("Lower_CI" = c(fe_cis[1],fe_cis[1] + fe_cis[5],  # Create data frame with all estimates
                          fe_cis[2],fe_cis[2] + fe_cis[6],
                          fe_cis[3],fe_cis[3] + fe_cis[7],
                          fe_cis[4],fe_cis[4] + fe_cis[8]),
                          "Upper_CI" = c(fe_cis[9],fe_cis[9] + fe_cis[13],
                          fe_cis[10],fe_cis[10] + fe_cis[14],
                          fe_cis[11],fe_cis[11] + fe_cis[15],
                          fe_cis[12],fe_cis[12] + fe_cis[16]))

# ---------------------------------------------------------------- Merge data sets
fe_values_overall <- cbind(fe_values_estimates, fe_cis_values)
fe_values_overall <- fe_values_overall %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# view and export
View(fe_values_overall)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group,
    "Phase Velocity Summary" = desc_summary,
    "Main Model Fit Stats" = fit_stats,
    "Between Test Comparison" = fe_values_overall
  ),
  "study_2_results.xlsx"
)

# ---------------------------------------------------------------- Visualise with forest plots
custom_colors <- c("1800mTT" = "#1b9e77", "6minDT" = "#d95f02")  # Teal & Orange

p_fe_int <- fe_values_overall %>% 
  filter(Interval == "Start") %>% 
  ggplot(aes(x = Interval, y = Estimate, fill = Test)) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), 
                colour = "grey40", width = 0.05, position = position_dodge(width = 0.25)) +
  geom_point(position = position_dodge(width = 0.25), size = 3.2, shape = 21, stroke = .35) +
  scale_fill_manual(values = custom_colors) +
  scale_y_continuous(limits = c(17.25,18.75), breaks = seq(17.5,18.5,.5)) +
  labs(subtitle = "A",
       x = "",  
       y = expression(bold("Mean Velocity (km·h"^-1*")")),  
       fill = "Test") +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 16, face = "plain"),
        axis.text.y = element_text(size = 16, face = "plain"),
        axis.title.x = element_text(size = 20, face = "bold"),
        axis.title.y = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 16, face = "plain"),
        legend.title = element_text(size = 16, face = "bold"),
        axis.ticks.x = element_blank(),
        axis.line.x.bottom = element_line(size = .25, colour = "grey25"),
        axis.line.y.left = element_line(size = .25, colour = "grey25"),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(linetype = "dashed", colour = "grey90"),
        panel.grid.minor.y = element_blank(),
        plot.subtitle = element_text(size = 30, face = "bold"),
        legend.background = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank())

p_fe_slope <- fe_values_overall %>% 
  filter(Interval != "Start") %>% 
  ggplot(aes(x = Interval, y = Estimate, fill = Test)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), 
                colour = "grey40", width = 0.1, position = position_dodge(width = 0.25)) +
  geom_point(position = position_dodge(width = 0.25), size = 3.2, shape = 21, stroke = .35) +
  scale_fill_manual(values = custom_colors) +
  labs(subtitle = "B",
    x = "Phase",  
    y = expression(bold("Rate of Change in Velocity (km·h"^-1*")")),  
    fill = "Test") +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 16, face = "plain"),
        axis.text.y = element_text(size = 16, face = "plain"),
        axis.title.x = element_text(size = 20, face = "bold"),
        axis.title.y = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 16, face = "plain"),
        legend.title = element_text(size = 16, face = "bold"),
        axis.ticks.x = element_blank(),
        axis.line.x.bottom = element_line(size = .25, colour = "grey25"),
        axis.line.y.left = element_line(size = .25, colour = "grey25"),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(linetype = "dashed", colour = "grey90"),
        panel.grid.minor.y = element_blank(),
        plot.subtitle = element_text(size = 30, face = "bold"),
        legend.background = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank())
  
ggpubr::ggarrange(p_fe_int, p_fe_slope, nrow = 2, common.legend = T, legend = "right")

# export plot
ggsave("Start Velocity and Slopes By Phase.png", bg = 'white')
  
## ---------------------- Comparing within tests (between-athlete variability) ---------------------- ##
# ---------------------------------------------------------------- Extract random slopes
random_slopes <- as.data.frame(ranef(model_spline)$`player_id:test`)

random_slopes <- random_slopes %>% 
  mutate(player_id_test = rownames(random_slopes),
         player_id = sub(":.*", "", player_id_test),
         Test = sub(".*:", "", player_id_test)) %>% glimpse()


# ---------------------------------------------------------------- Convert to long format for easier plotting
random_slopes_long <- pivot_longer(random_slopes, cols = starts_with("lspline")) %>% 
  mutate(phase = case_when(name == "lspline(Perc_stan, c(3, 8))1" ~ "0–30%",
                           name == "lspline(Perc_stan, c(3, 8))2" ~ "30–80%",
                           name == "lspline(Perc_stan, c(3, 8))3" ~ "80–100%",
                           TRUE ~ NA_character_)) 

# ---------------------------------------------------------------- Visualise between athlete variability in pacing in each interval
ggplot(random_slopes_long, aes(x = value, y = player_id, fill = Test)) +
  geom_vline(xintercept = 0, linetype = "solid", color = "black") +  # Reference line at 0
  geom_point(shape = 21, alpha = .8, size = 3.2, colour = "black") +  # Show estimated slopes
  scale_fill_manual(values = c("#1b9e77", "#d95f02")) +  # Custom fill colours for test conditions
  labs(subtitle = "",
       y = "Player",  
       x = expression(bold("Mean Velocity Change (km·h"^-1*")")),  
       fill = "Test") +
  facet_wrap(~ phase) +
  xlim(-2, 2) +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 16, face = "plain"),
        axis.text.y = element_blank(),
        axis.title.x = element_text(size = 20, face = "bold"),
        axis.title.y = element_text(size = 20, face = "bold"),
        legend.text = element_text(size = 16, face = "plain"),
        legend.title = element_text(size = 16, face = "bold"),
        axis.ticks.x = element_blank(),
        axis.line.x.bottom = element_line(size = .25, colour = "grey25"),
        axis.line.y.left = element_line(size = .25, colour = "grey25"),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(linetype = "dashed", colour = "grey90"),
        panel.grid.minor.y = element_blank(),
        plot.subtitle = element_text(face = "bold"),
        legend.background = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        strip.background = element_rect(fill = "grey80"), strip.text = element_text(size = 16, face = "bold"))

# export plot
ggsave("Within and Between-Athlete Variability Forrest Plot.png", bg = 'white')

# ---------------------------------------------------------------- Extract between-athlete estimate SD for each spline interval and within test
between_athlete_sd <- random_slopes_long %>% 
  group_by(Test, phase) %>% 
  summarise(sd_between = sd(value)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

between_athlete_sd

# view and export
View(between_athlete_sd)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group,
    "Phase Velocity Summary" = desc_summary,
    "Main Model Fit Stats" = fit_stats,
    "Between Test Comparison" = fe_values_overall,
    "Between athlete SD" = between_athlete_sd
  ),
  "study_2_results.xlsx"
)

# ---------------------------------------------------------------- Extract within-athlete estimate SD for each spline interval across tests
within_athlete_diff <- random_slopes_long %>% 
  group_by(player_id, phase) %>% 
  summarise(diff = diff(value))

within_athlete_sd <- within_athlete_diff %>% 
  group_by(phase) %>% 
  summarise(sd_within = sd(diff)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

within_athlete_sd

# view and export
View(within_athlete_sd)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group,
    "Phase Velocity Summary" = desc_summary,
    "Main Model Fit Stats" = fit_stats,
    "Between Test Comparison" = fe_values_overall,
    "Between athlete SD" = between_athlete_sd,
    "Within athlete SD" = within_athlete_sd
  ),
  "study_2_results.xlsx"
)



# Extract variance components --------------------------------------------------
variance_components <- as.data.frame(VarCorr(model_spline))

# between-individual variance (random intercept variance)
between_variance <- round(variance_components$vcov[1], 2)

# within-individual variance (residual variance)
within_variance <- round(attr(VarCorr(model_spline), "sc")^2, 2) 

# calculate ICC (Intra-class correlation coefficient)
ICC <- round(between_variance / (between_variance + within_variance), 2)

# calculate % of total variance
variance_explained <- round((between_variance / (between_variance + within_variance)) * 100, 2)
within_variance_explained <- round(100 - variance_explained, 2)

# combine into df
variance_df <- data.frame(
  Component = c("Between-Athlete Variance", 
                "Within-Athlete Variance", 
                "Total Variance Explained (ICC)"),
  Estimate = c(between_variance, within_variance, ICC),
  Percentage = c(paste0(variance_explained, "%"), 
                 paste0(within_variance_explained, "%"), 
                 paste0(variance_explained, "%")))

# view and export
View(variance_df)
write_xlsx(
  list(
    "Participant Characteristics" = parcharacteristics,
    "Position Counts" = position_counts,
    "Enviro Summary" = enviro_summary,
    "GPS Quality" = gps_quality,
    "TD Summary" = total_distance_summary,
    "MAS Calc Methods Summary" = data_summary,
    "Percent Completion Summary" = df_velocity_summary_group,
    "Phase Velocity Summary" = desc_summary,
    "Main Model Fit Stats" = fit_stats,
    "Between Test Comparison" = fe_values_overall,
    "Between athlete SD" = between_athlete_sd,
    "Within athlete SD" = within_athlete_sd,
    "Overall Variance" = variance_df
  ),
  "study_2_results.xlsx"
)


# cite R, packages used, RStudio and environment -------------------------------
# R, packages & package versions
cite_packages(cite.tidyverse = TRUE,
              out.format = "docx",
              include.RStudio = TRUE,
              out.dir = ".") # creates .docx with table of packages, versions and in-text citations; formatted paragraph and full refs

# RStudio
RStudio.Version()

# environment
sessionInfo()




# TO DO ------------------------------------------------------------------------

# 



