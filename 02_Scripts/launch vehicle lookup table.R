library(dplyr)
library(lubridate)
library(janitor)
library(stringdist)
library(openxlsx)
library(shiny)
library(tidyr)
library(fidelistools)
library(ggplot2)
library(janitor)
library(rlang)

source("02_Scripts/Analysis Functions Launch.R")

# Successive Clean Launches ----------------------------------------------------

# Define the reusable function
get_successive_clean <- function(data, group_var) {
  group_var_sym <- sym(group_var)
  suffix <- gsub("vehicle_", "", group_var)  # 'family' or 'type'
  
  data %>%
    arrange(!!group_var_sym, launch_date) %>%
    group_by(!!group_var_sym) %>%
    mutate(
      failure_flag = ifelse(failed, 1, 0),
      failure_group = cumsum(failure_flag),
      successive_clean = sequence(rle(failure_group)$lengths)
    ) %>%
    summarise(
      !!paste0("successive_clean_", suffix) := last(successive_clean),
      .groups = "drop"
    )
}


# Run the function for vehicle_family and vehicle_type
family_successive_clean <- get_successive_clean(Launches, "vehicle_family")
type_successive_clean <- get_successive_clean(Launches, "vehicle_type")

# Months Since Most Recent Launch ----------------------------------------------
get_months_since_last_launch <- function(data, group_var, reference_date = Sys.Date()) {
  group_var_sym <- sym(group_var)
  suffix <- gsub("vehicle_", "", group_var)  # 'family' or 'type'
  
  data %>%
    group_by(!!group_var_sym) %>%
    summarise(
      !!paste0("most_recent_launch_", suffix) :=
        format(as.Date(max(launch_date, na.rm = TRUE)), "%Y-%m-%d"),
      !!paste0("months_since_last_launch_", suffix) :=
        interval(max(launch_date, na.rm = TRUE), reference_date) %/% months(1),
      .groups = "drop"
    )
}

family_months_since_last <- get_months_since_last_launch(Launches, "vehicle_family")
type_months_since_last <- get_months_since_last_launch(Launches, "vehicle_type")

# Launch Stats -----------------------------------------------------------------

get_launch_stats <- function(data, group_var) {
  group_var_sym <- sym(group_var)
  
  suffix <- gsub("vehicle_", "", group_var)  # Get 'family' or 'type'
  
  data %>%
    group_by(!!group_var_sym) %>%
    summarise(
      !!paste0("number_of_launches_", suffix) := n(),
      !!paste0("number_of_failures_", suffix) := sum(failed == TRUE),
      !!paste0("historic_failure_rate_", suffix) := 
        sum(failed == TRUE) / n(),
      .groups = "drop"
    )
}

# Run it for vehicle_family and vehicle_type
family_launch_stats <- get_launch_stats(Launches, "vehicle_family")
type_launch_stats <- get_launch_stats(Launches, "vehicle_type")

# --- 5) Main summary at provider + family + type level ---
LaunchVehicleLookup <- Launches %>%
  group_by(launch_provider, vehicle_family, vehicle_type) %>%
  summarise(
    number_of_launches = n(),
    number_of_failures = sum(failed == TRUE),
    historic_failure_rate = number_of_failures / number_of_launches,
    .groups = "drop"
  ) %>%
  # Join in family and type stats and successive counts
  left_join(family_successive_clean, by = "vehicle_family") %>%
  left_join(type_successive_clean, by = "vehicle_type") %>%
  left_join(family_launch_stats, by = "vehicle_family") %>%
  left_join(type_launch_stats, by = "vehicle_type") %>%
  left_join(family_months_since_last, by = "vehicle_family") %>%
  left_join(type_months_since_last, by = "vehicle_type") %>%
  clean_names()

# Export to Excel --------------------------------------------------------------

fidelisXlSaveSheet(
  file_path = "03_Outputs/paramtableLaunchHistoryLookup.xlsx",
  sheet_name = "data",
  LaunchVehicleLookup
)