# --- Analysis Functions SpaceCraft.R (revised) ---

library(dplyr)
library(lubridate)
library(janitor)
library(tidyr)
library(ggplot2)
library(scales)
library(shiny)
library(fidelistools)

DAYS_PER_YEAR  <- 365.25
DAYS_PER_MONTH <- 30.44

# --------------------------
# Load Data (kept quiet when embedded in Shiny)
# --------------------------
SpaceCraft <- fidelisSqlQueryNoSql(
  server="Lon-sqlp-v005",
  database = "SpaceTrax_Data",
  table = "[dbo].[tbl_SpaceCraft]",
  selectColumns = c(
    "Seradata Spacecraft ID", "Launch Date", "Bus Type", "Bus Family",
    "Bus Manufacturer", "Prime Manufacturer", "Is Active", "Inactive Date", "Design Life (days)",
    "Orbit Category", "Bus Manufacturer Country"
  )
) %>%
  filter(`Launch Date` < today())

Events <- fidelisSqlQueryNoSql(
  server = "Lon-sqlp-v005",
  database = "SpaceTrax_Data",
  table = "[dbo].[tbl_Events]",
  selectColumns = c(
    "Seradata Spacecraft ID", "Event Date And Time",
    "Capability Loss (percent fraction)", "Spacecraft Event Description"
  )
) %>%
  filter(`Capability Loss (percent fraction)` > 0) %>%
  janitor::clean_names() %>%
  mutate(
    lv_related = grepl("Launcher", spacecraft_event_description, ignore.case = TRUE) |
      grepl("^suborbital launch:", spacecraft_event_description, ignore.case = TRUE),
    satellite_related = grepl("Satellite", spacecraft_event_description, ignore.case = TRUE) &
      !grepl("successfully", spacecraft_event_description, ignore.case = TRUE)
  ) %>%
  filter(satellite_related | !lv_related)

# --------------------------
# Pre-process
# --------------------------
SpaceCraft <- SpaceCraft %>%
  janitor::clean_names() %>%
  mutate(
    launch_date      = as.Date(launch_date),
    inactive_date    = as.Date(inactive_date),
    design_life_days = as.numeric(design_life_days),
    is_active        = ifelse(is.na(is_active), TRUE, is_active)
  ) %>%
  filter(year(launch_date) >= 2000)

Events <- Events %>%
  janitor::clean_names() %>%
  mutate(
    event_date_and_time            = as.Date(event_date_and_time),
    capability_loss_fraction_event = capability_loss_percent_fraction
  ) %>%
  left_join(
    SpaceCraft %>% select(seradata_spacecraft_id, bus_type),
    by = "seradata_spacecraft_id"
  ) %>%
  filter(event_date_and_time < today())

if (interactive()) {
  cat("--- SpaceCraft Data (First 5) ---\n"); print(head(SpaceCraft, 5)); cat("\n")
  cat("--- Events Data (First 5) ---\n");     print(head(Events, 5));     cat("\n")
}

# --------------------------
# Helper: apply multi-field filters
# --------------------------
.apply_filters <- function(df, filter_on = NULL) {
  if (!is.null(filter_on) && length(filter_on) > 0) {
    for (colname in names(filter_on)) {
      vals <- filter_on[[colname]]
      if (!is.null(vals) && length(vals) > 0) {
        df <- df %>% filter(.data[[colname]] %in% vals)
      }
    }
  }
  df
}

# --------------------------
# Frequency
# --------------------------
calculate_loss_probabilities_summary <- function(
    SpaceCraft,
    Events,
    filter_on           = NULL,
    group_vars          = c("bus_type"),
    sequence_group      = "bus_type",
    life_time_range     = NULL,
    life_time_range_cat = NULL
) {
  SpaceCraft <- .apply_filters(SpaceCraft, filter_on)
  
  SpaceCraft <- SpaceCraft %>%
    mutate(
      launch_date   = as.Date(launch_date),
      inactive_date = as.Date(inactive_date),
      is_active     = ifelse(is.na(is_active), TRUE, is_active)
    ) %>%
    group_by(across(all_of(sequence_group))) %>%
    arrange(launch_date) %>%
    mutate(launch_sequence = row_number()) %>%
    ungroup()
  
  Events <- Events %>%
    mutate(event_date_and_time = as.Date(event_date_and_time)) %>%
    select(seradata_spacecraft_id, event_date_and_time)
  
  Events_merged <- Events %>%
    left_join(
      SpaceCraft %>% select(seradata_spacecraft_id, launch_date, inactive_date),
      by = "seradata_spacecraft_id"
    ) %>%
    filter(!is.na(launch_date)) %>%
    filter(is.na(inactive_date) | event_date_and_time <= (inactive_date + 1)) %>%
    mutate(
      days_since_launch = as.numeric(event_date_and_time - launch_date),
      time_since_launch = case_when(
        life_time_range_cat == "year"  ~ days_since_launch / DAYS_PER_YEAR,
        life_time_range_cat == "month" ~ days_since_launch / DAYS_PER_MONTH,
        TRUE ~ NA_real_
      )
    )
  
  if (!is.null(life_time_range) && !is.null(life_time_range_cat)) {
    Events_merged <- Events_merged %>%
      filter(
        time_since_launch >= life_time_range[1],
        time_since_launch <= life_time_range[2]
      )
  }
  
  spacecraft_with_events <- Events_merged %>%
    distinct(seradata_spacecraft_id) %>%
    mutate(has_event = TRUE)
  
  if (!is.null(life_time_range) && !is.null(life_time_range_cat)) {
    unit_days <- ifelse(life_time_range_cat == "year", DAYS_PER_YEAR, DAYS_PER_MONTH)
    min_days <- life_time_range[1] * unit_days
    max_days <- life_time_range[2] * unit_days
  } else {
    min_days <- 0
    max_days <- Inf
  }
  
  sat_window <- SpaceCraft %>%
    mutate(
      window_start   = launch_date + min_days,
      window_end     = launch_date + max_days,
      exposure_start = pmax(launch_date, window_start, na.rm = TRUE),
      exposure_end   = pmin(coalesce(inactive_date, window_end), window_end, na.rm = TRUE),
      exposure_days  = pmax(0, as.numeric(exposure_end - exposure_start)),
      exposure_years = exposure_days / DAYS_PER_YEAR,
      valid_in_window = exposure_days > 0
    ) %>%
    filter(valid_in_window)
  
  summary_data <- sat_window %>%
    left_join(spacecraft_with_events, by = "seradata_spacecraft_id") %>%
    mutate(has_event = ifelse(is.na(has_event), FALSE, has_event)) %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      spacecraft_count      = n(),
      spacecraft_with_event = sum(has_event),
      loss_probability      = spacecraft_with_event / spacecraft_count,
      total_exposure_years  = sum(exposure_years),
      .groups = "drop"
    )
  
  events_summary <- Events_merged %>%
    left_join(SpaceCraft %>% select(seradata_spacecraft_id, all_of(group_vars)),
              by = "seradata_spacecraft_id") %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(total_events = n(), .groups = "drop")
  
  summary_data %>%
    left_join(events_summary, by = group_vars) %>%
    mutate(
      total_events = replace_na(total_events, 0),
      frequency    = ifelse(total_exposure_years > 0, total_events / total_exposure_years, NA_real_)
    )
}

# --------------------------
# Severity
# --------------------------
calculate_spacecraft_loss_severity_summary <- function(
    SpaceCraft,
    Events,
    filter_on           = NULL,
    group_vars          = c("bus_type"),
    sequence_group      = "bus_type",
    life_time_range     = NULL,
    life_time_range_cat = NULL
) {
  SpaceCraft <- .apply_filters(SpaceCraft, filter_on)
  
  SpaceCraft <- SpaceCraft %>%
    mutate(
      launch_date   = as.Date(launch_date),
      inactive_date = as.Date(inactive_date),
      is_active     = ifelse(is.na(is_active), TRUE, is_active)
    ) %>%
    group_by(across(all_of(sequence_group))) %>%
    arrange(launch_date) %>%
    mutate(launch_sequence = row_number()) %>%
    ungroup()
  
  Events <- Events %>%
    mutate(
      event_date_and_time            = as.Date(event_date_and_time),
      capability_loss_fraction_event = capability_loss_percent_fraction
    ) %>%
    select(seradata_spacecraft_id, event_date_and_time, capability_loss_fraction_event)
  
  Events_merged <- Events %>%
    left_join(
      SpaceCraft %>% select(seradata_spacecraft_id, launch_date, inactive_date),
      by = "seradata_spacecraft_id"
    ) %>%
    filter(!is.na(launch_date)) %>%
    filter(is.na(inactive_date) | event_date_and_time <= (inactive_date + 1)) %>%
    mutate(
      days_since_launch = as.numeric(event_date_and_time - launch_date),
      time_since_launch = case_when(
        life_time_range_cat == "year"  ~ days_since_launch / DAYS_PER_YEAR,
        life_time_range_cat == "month" ~ days_since_launch / DAYS_PER_MONTH,
        TRUE ~ NA_real_
      )
    )
  
  if (!is.null(life_time_range) && !is.null(life_time_range_cat)) {
    Events_merged <- Events_merged %>%
      filter(
        time_since_launch >= life_time_range[1],
        time_since_launch <= life_time_range[2]
      )
  }
  
  spacecraft_severity <- Events_merged %>%
    group_by(seradata_spacecraft_id) %>%
    summarise(
      total_capability_loss_over_period = sum(capability_loss_fraction_event, na.rm = TRUE),
      .groups = "drop"
    )
  
  severity_summary <- SpaceCraft %>%
    left_join(spacecraft_severity, by = "seradata_spacecraft_id") %>%
    filter(!is.na(total_capability_loss_over_period)) %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(
      spacecraft_with_losses = n(),
      avg_capability_loss    = mean(total_capability_loss_over_period),
      .groups = "drop"
    )
  
  SpaceCraft %>%
    distinct(across(all_of(group_vars))) %>%
    left_join(severity_summary, by = group_vars) %>%
    mutate(
      spacecraft_with_losses = replace_na(spacecraft_with_losses, 0L),
      avg_capability_loss    = replace_na(avg_capability_loss, 0)
    )
}

# --------------------------
# Severity ECDF
# --------------------------
calculate_loss_severity_ecdf <- function(
    SpaceCraft,
    Events,
    filter_on           = NULL,
    group_vars          = c("bus_type"),
    sequence_group      = "bus_type",
    life_time_range     = NULL,
    life_time_range_cat = NULL,
    bin_width           = 0.1
) {
  SpaceCraft <- .apply_filters(SpaceCraft, filter_on)
  
  SpaceCraft <- SpaceCraft %>%
    mutate(
      launch_date      = as.Date(launch_date),
      inactive_date    = as.Date(inactive_date),
      design_life_days = as.numeric(design_life_days),
      is_active        = ifelse(is.na(is_active), TRUE, is_active)
    ) %>%
    group_by(across(all_of(sequence_group))) %>%
    arrange(launch_date) %>%
    mutate(launch_sequence = row_number()) %>%
    ungroup()
  
  Events <- Events %>%
    mutate(
      event_date_and_time            = as.Date(event_date_and_time),
      capability_loss_fraction_event = capability_loss_percent_fraction
    ) %>%
    select(seradata_spacecraft_id, event_date_and_time, capability_loss_fraction_event)
  
  Events_merged <- Events %>%
    left_join(
      SpaceCraft %>% select(
        seradata_spacecraft_id, launch_date, inactive_date,
        design_life_days, all_of(group_vars), launch_sequence
      ),
      by = "seradata_spacecraft_id"
    ) %>%
    filter(!is.na(launch_date), !is.na(design_life_days), design_life_days > 0) %>%
    filter(is.na(inactive_date) | event_date_and_time <= (inactive_date + 1)) %>%
    mutate(days_since_launch = as.numeric(event_date_and_time - launch_date))
  
  if (!is.null(life_time_range) && !is.null(life_time_range_cat)) {
    divisor <- ifelse(life_time_range_cat == "year", DAYS_PER_YEAR,
                      ifelse(life_time_range_cat == "month", DAYS_PER_MONTH, NA))
    if (is.na(divisor)) stop("life_time_range_cat must be 'year' or 'month'")
    Events_merged <- Events_merged %>%
      mutate(time_since_launch = days_since_launch / divisor) %>%
      filter(
        time_since_launch >= life_time_range[1],
        time_since_launch <= life_time_range[2]
      )
  }
  
  spacecraft_losses <- Events_merged %>%
    group_by(seradata_spacecraft_id) %>%
    summarise(
      total_capability_loss_over_period = sum(capability_loss_fraction_event, na.rm = TRUE),
      across(all_of(group_vars), dplyr::first),
      .groups = "drop"
    ) %>%
    filter(!is.na(total_capability_loss_over_period), total_capability_loss_over_period >= 0) %>%
    mutate(total_capability_loss_over_period = pmin(total_capability_loss_over_period, 1.0))
  
  max_loss   <- max(1, max(spacecraft_losses$total_capability_loss_over_period, na.rm = TRUE))
  bin_breaks <- seq(0, max_loss + bin_width, by = bin_width)
  bin_labels <- head(bin_breaks, -1)
  
  binned_losses <- spacecraft_losses %>%
    mutate(bin = cut(
      total_capability_loss_over_period,
      breaks = bin_breaks, include.lowest = TRUE, right = FALSE, labels = bin_labels
    )) %>%
    filter(!is.na(bin)) %>%
    group_by(across(all_of(group_vars)), bin) %>%
    summarise(bin_count = n(), .groups = "drop")
  
  total_spacecraft <- spacecraft_losses %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(total_spacecraft = n(), .groups = "drop")
  
  binned_losses %>%
    left_join(total_spacecraft, by = group_vars) %>%
    arrange(across(all_of(group_vars)), bin) %>%
    group_by(across(all_of(group_vars))) %>%
    mutate(
      cumulative_count       = cumsum(bin_count),
      cumulative_probability = cumulative_count / total_spacecraft
    ) %>%
    ungroup() %>%
    mutate(
      bin_lower = as.numeric(as.character(bin)),
      bin_upper = bin_lower + bin_width
    ) %>%
    select(all_of(group_vars), bin_lower, bin_upper, cumulative_probability)
}

# --------------------------
# Relative Event Timing ECDF
# --------------------------
calculate_relative_event_ecdf <- function(
    SpaceCraft,
    Events,
    group_vars     = c("bus_type"),
    sequence_group = "bus_type",
    bin_width      = 0.1,
    sequence_by    = NULL,
    sequence_range = NULL
) {
  SpaceCraft <- SpaceCraft %>%
    mutate(
      launch_date      = as.Date(launch_date),
      inactive_date    = as.Date(inactive_date),
      design_life_days = as.numeric(design_life_days),
      is_active        = ifelse(is.na(is_active), TRUE, is_active),
      launch_year      = lubridate::year(launch_date)
    )
  
  if (is.null(sequence_by)) {
    SpaceCraft <- SpaceCraft %>%
      group_by(across(all_of(sequence_group))) %>%
      arrange(launch_date) %>%
      mutate(launch_sequence = row_number()) %>%
      ungroup()
  }
  
  missing_vars <- setdiff(group_vars, names(SpaceCraft))
  if (length(missing_vars) > 0) {
    stop(paste("Missing grouping variables in SpaceCraft:", paste(missing_vars, collapse = ", ")))
  }
  
  Events <- Events %>%
    mutate(event_date_and_time = as.Date(event_date_and_time)) %>%
    select(seradata_spacecraft_id, event_date_and_time)
  
  spacecraft_cols <- c("seradata_spacecraft_id", "launch_date", "inactive_date", "design_life_days", group_vars)
  if (is.null(sequence_by)) spacecraft_cols <- c(spacecraft_cols, "launch_sequence")
  
  Events_merged <- Events %>%
    left_join(SpaceCraft %>% select(all_of(spacecraft_cols)), by = "seradata_spacecraft_id") %>%
    filter(!is.na(launch_date), !is.na(design_life_days), design_life_days > 0) %>%
    filter(is.na(inactive_date) | event_date_and_time <= (inactive_date + 1)) %>%
    filter(!if_any(all_of(group_vars), is.na))
  
  Events_merged <- Events_merged %>%
    mutate(
      days_since_launch   = as.numeric(event_date_and_time - launch_date),
      relative_event_time = days_since_launch / design_life_days
    ) %>%
    filter(!is.na(relative_event_time), relative_event_time >= 0)
  
  if (!is.null(sequence_by)) {
    Events_merged <- Events_merged %>%
      mutate(
        launch_sequence = case_when(
          sequence_by == "year"  ~ floor(days_since_launch / DAYS_PER_YEAR),
          sequence_by == "month" ~ floor(days_since_launch / DAYS_PER_MONTH),
          TRUE ~ NA_real_
        )
      )
    if (!is.null(sequence_range)) {
      Events_merged <- Events_merged %>%
        filter(launch_sequence >= sequence_range[1], launch_sequence <= sequence_range[2])
    }
  }
  
  max_rel   <- max(1, max(Events_merged$relative_event_time, na.rm = TRUE))
  bin_breaks <- seq(0, max_rel + bin_width, by = bin_width)
  bin_labels <- head(bin_breaks, -1)
  
  Events_binned <- Events_merged %>%
    mutate(bin = cut(
      relative_event_time,
      breaks = bin_breaks, include.lowest = TRUE, right = FALSE, labels = bin_labels
    )) %>%
    filter(!is.na(bin)) %>%
    group_by(across(all_of(group_vars)), bin) %>%
    summarise(bin_count = n(), .groups = "drop")
  
  total_by_group <- Events_merged %>%
    group_by(across(all_of(group_vars))) %>%
    summarise(total_events = n(), .groups = "drop")
  
  Events_binned %>%
    left_join(total_by_group, by = group_vars) %>%
    arrange(across(all_of(group_vars)), bin) %>%
    group_by(across(all_of(group_vars))) %>%
    mutate(
      cumulative_count       = cumsum(bin_count),
      cumulative_probability = cumulative_count / total_events
    ) %>%
    ungroup() %>%
    mutate(
      bin_lower = as.numeric(as.character(bin)),
      bin_upper = bin_lower + bin_width
    ) %>%
    select(all_of(group_vars), bin_lower, bin_upper, cumulative_probability)
}

# --------------------------
# Backing Data (single, final)
# --------------------------
get_spacecraft_loss_backing_data <- function(
    SpaceCraft,
    Events,
    filter_on           = NULL,
    sequence_group      = "bus_type",
    life_time_range     = NULL,
    life_time_range_cat = NULL,
    max_launch_sequence = NULL
) {
  MAX_DESC <- 10
  MAX_FULL_DESC_LENGTH <- 5000
  
  SpaceCraft <- .apply_filters(SpaceCraft, filter_on)
  
  SpaceCraft <- SpaceCraft %>%
    mutate(
      launch_date      = as.Date(launch_date),
      inactive_date    = as.Date(inactive_date),
      design_life_days = as.numeric(design_life_days),
      is_active        = ifelse(is.na(is_active), TRUE, is_active)
    ) %>%
    group_by(across(all_of(sequence_group))) %>%
    arrange(launch_date) %>%
    mutate(launch_sequence = row_number()) %>%
    ungroup()
  
  if (!is.null(max_launch_sequence)) {
    SpaceCraft <- SpaceCraft %>% filter(launch_sequence <= max_launch_sequence)
  }
  
  Events <- Events %>%
    mutate(
      event_date_and_time            = as.Date(event_date_and_time),
      capability_loss_fraction_event = capability_loss_percent_fraction
    ) %>%
    select(seradata_spacecraft_id, event_date_and_time, capability_loss_fraction_event, spacecraft_event_description)
  
  Events_merged <- Events %>%
    left_join(
      SpaceCraft %>% select(seradata_spacecraft_id, launch_date, inactive_date, design_life_days, launch_sequence),
      by = "seradata_spacecraft_id"
    ) %>%
    filter(!is.na(launch_date), !is.na(design_life_days), design_life_days > 0) %>%
    filter(is.na(inactive_date) | event_date_and_time <= (inactive_date + 1)) %>%
    mutate(
      days_since_launch  = as.numeric(event_date_and_time - launch_date),
      year_since_launch  = floor(days_since_launch / DAYS_PER_YEAR),
      month_since_launch = floor(days_since_launch / DAYS_PER_MONTH)
    )
  
  # If no events remain after filter — return empty but valid objects
  if (nrow(Events_merged) == 0) {
    empty_df <- tibble()
    return(list(
      data = SpaceCraft %>%
        mutate(
          total_capability_loss_over_period = 0,
          has_event = FALSE,
          event_count_in_range = 0,
          event_descriptions_sampled = NA_character_,
          event_descriptions_full = NA_character_,
          first_event_date_in_range = as.Date(NA),
          months_since_launch_first_event_in_range = NA_real_,
          years_since_launch_first_event_in_range  = NA_real_
        ),
      events_detailed = empty_df,
      plot0 = ggplot() + theme_void() + labs(title = "No events found"),
      plot1_loss_frequency_over_time = ggplot() + theme_void() + labs(title = "No events to plot"),
      plot2_avg_severity_over_time   = ggplot() + theme_void() + labs(title = "No event severities")
    ))
  }
  
  # Lifetime window
  if (!is.null(life_time_range) && !is.null(life_time_range_cat)) {
    divisor <- ifelse(life_time_range_cat == "year", DAYS_PER_YEAR,
                      ifelse(life_time_range_cat == "month", DAYS_PER_MONTH, NA))
    if (is.na(divisor)) stop("life_time_range_cat must be 'year' or 'month'")
    Events_merged <- Events_merged %>%
      mutate(time_since_launch = days_since_launch / divisor) %>%
      filter(time_since_launch >= life_time_range[1],
             time_since_launch <= life_time_range[2])
  }
  
  # Aggregates
  spacecraft_with_loss <- Events_merged %>%
    group_by(seradata_spacecraft_id) %>%
    summarise(
      total_capability_loss_over_period = sum(capability_loss_fraction_event, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(total_capability_loss_over_period = pmin(total_capability_loss_over_period, 1.0))
  
  event_descriptions_sampled <- Events_merged %>%
    group_by(seradata_spacecraft_id) %>%
    summarise(
      event_descriptions_sampled = {
        descs  <- unique(spacecraft_event_description)
        pasted <- paste(head(descs, MAX_DESC), collapse = "; ")
        if (length(descs) > MAX_DESC) paste0(pasted, "; ...") else pasted
      },
      .groups = "drop"
    )
  
  event_descriptions_full <- Events_merged %>%
    group_by(seradata_spacecraft_id) %>%
    summarise(
      event_descriptions_full = {
        descs  <- unique(spacecraft_event_description)
        pasted <- paste(descs, collapse = "; ")
        if (nchar(pasted) > MAX_FULL_DESC_LENGTH) {
          paste0(substr(pasted, 1, MAX_FULL_DESC_LENGTH), "... [TRUNCATED]")
        } else pasted
      },
      .groups = "drop"
    )
  
  event_timing <- Events_merged %>%
    group_by(seradata_spacecraft_id) %>%
    summarise(
      first_event_date_in_range = min(event_date_and_time, na.rm = TRUE),
      event_count_in_range = n(),
      months_since_launch_first_event_in_range = as.numeric(first_event_date_in_range - min(launch_date)) / DAYS_PER_MONTH,
      years_since_launch_first_event_in_range  = as.numeric(first_event_date_in_range - min(launch_date)) / DAYS_PER_YEAR,
      .groups = "drop"
    )
  
  backing_data <- SpaceCraft %>%
    left_join(spacecraft_with_loss,       by = "seradata_spacecraft_id") %>%
    left_join(event_timing,               by = "seradata_spacecraft_id") %>%
    left_join(event_descriptions_sampled, by = "seradata_spacecraft_id") %>%
    left_join(event_descriptions_full,    by = "seradata_spacecraft_id") %>%
    mutate(
      total_capability_loss_over_period = replace_na(total_capability_loss_over_period, 0),
      has_event = total_capability_loss_over_period > 0
    )
  
  events_detailed <- Events_merged %>%
    select(
      seradata_spacecraft_id,
      event_date_and_time,
      capability_loss_fraction_event,
      spacecraft_event_description,
      year_since_launch, month_since_launch
    ) %>%
    arrange(seradata_spacecraft_id, event_date_and_time)
  
  plot0 <- ggplot(backing_data, aes(x = launch_sequence, y = total_capability_loss_over_period, fill = has_event)) +
    geom_col() +
    labs(
      title = "Total Capability Loss by Launch Sequence",
      x = "Launch Sequence",
      y = "Total Capability Loss",
      fill = "Has Event"
    ) + theme_minimal()
  
  all_years <- 0:max(Events_merged$year_since_launch, na.rm = TRUE)
  all_sats <- SpaceCraft %>% select(seradata_spacecraft_id, launch_date, inactive_date, is_active)
  
  sat_year_grid <- expand.grid(
    year_since_launch = all_years,
    seradata_spacecraft_id = all_sats$seradata_spacecraft_id
  ) %>%
    left_join(all_sats, by = "seradata_spacecraft_id") %>%
    mutate(
      eligible_date       = launch_date + years(year_since_launch),
      still_active        = is.na(inactive_date) | eligible_date <= (inactive_date + 1),
      valid_for_inclusion = still_active & (is_active | eligible_date <= Sys.Date())
    ) %>%
    filter(valid_for_inclusion)
  
  event_summary <- Events_merged %>%
    group_by(seradata_spacecraft_id, year_since_launch) %>%
    summarise(
      num_events   = n(),
      avg_severity = mean(capability_loss_fraction_event),
      .groups = "drop"
    )
  
  full_summary <- sat_year_grid %>%
    left_join(event_summary, by = c("seradata_spacecraft_id", "year_since_launch")) %>%
    mutate(
      num_events   = replace_na(num_events, 0),
      avg_severity = replace_na(avg_severity, 0)
    )
  
  plot1_data <- full_summary %>%
    group_by(year_since_launch) %>%
    summarise(
      avg_events_per_sat = mean(num_events),
      spacecraft_count   = n(),
      .groups = "drop"
    )
  
  plot1 <- ggplot(plot1_data, aes(x = year_since_launch, y = avg_events_per_sat)) +
    geom_col() +
    geom_text(aes(label = spacecraft_count), vjust = -0.5, size = 3) +
    labs(
      title = "Avg Events per Satellite by Year Since Launch",
      x = "Year Since Launch",
      y = "Avg Events per Satellite"
    ) + theme_minimal()
  
  plot2_data <- full_summary %>%
    filter(avg_severity > 0) %>%
    group_by(year_since_launch) %>%
    summarise(
      avg_event_severity = mean(avg_severity),
      spacecraft_count   = n(),
      .groups = "drop"
    )
  
  plot2 <- ggplot(plot2_data, aes(x = year_since_launch, y = avg_event_severity)) +
    geom_col() +
    geom_text(aes(label = spacecraft_count), vjust = -0.5, size = 3) +
    labs(
      title = "Avg Event Severity by Year Since Launch",
      x = "Year Since Launch",
      y = "Avg Severity"
    ) + theme_minimal()
  
  list(
    data = backing_data,
    events_detailed = events_detailed,
    plot0 = plot0,
    plot1_loss_frequency_over_time = plot1,
    plot2_avg_severity_over_time   = plot2
  )
}
