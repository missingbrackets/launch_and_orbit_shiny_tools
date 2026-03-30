# ============================
# Libraries
# ============================
library(dplyr)
library(lubridate)
library(janitor)
library(stringr)
library(tidyr)
library(ggplot2)
library(openxlsx)
library(shiny)
library(stringdist)
library(fidelistools)

# ============================
# Load SpaceCraft data with launch metadata
# ============================
SpaceCraft <- fidelisSqlQueryNoSql(
  server = "Lon-sqlp-v005",
  database = "SpaceTrax_Data",
  table = "[dbo].[tbl_SpaceCraft]",
  selectColumns = c(
    "Seradata Spacecraft ID", "Seradata Launch ID",
    "Launch Date", "Launch Provider",
    "Vehicle Family", "Vehicle Type",
    "Vehicle Variant", "Vehicle Minor Variant",
    "Launch Provider Country", "Launch Type",
    "Bus Type", "Bus Manufacturer",
    "Is Active", "Inactive Date",
    "Design Life (days)", "Orbit Category"
  )
) %>%
  filter(`Launch Date` < today()) %>%
  clean_names()

# ============================
# Build unique launch-level dataset
# ============================
Launches <- SpaceCraft %>%
  filter(!is.na(seradata_launch_id)) %>%
  group_by(seradata_launch_id) %>%
  summarise(
    launch_date = min(launch_date, na.rm = TRUE),
    launch_provider = first(launch_provider),
    vehicle_family = first(vehicle_family),
    vehicle_type = first(vehicle_type),
    vehicle_variant = first(vehicle_variant),                   # added
    vehicle_minor_variant = first(vehicle_minor_variant),       # added
    launch_provider_country = first(launch_provider_country),
    launch_type = first(launch_type),
    spacecraft_count = n(),
    .groups = "drop"
  )

# ============================
# Load Events (for failures & descriptions)
# ============================
Events <- fidelisSqlQueryNoSql(
  server = "Lon-sqlp-v005",
  database = "SpaceTrax_Data",
  table = "[dbo].[tbl_Events]",
  selectColumns = c("Seradata Spacecraft ID", "Event Date And Time",
                    "Capability Loss (percent fraction)", "Spacecraft Event Description")
) %>%
  clean_names()

# Normalize date early
Events <- Events %>%
  mutate(event_date_and_time = as.POSIXct(event_date_and_time, tz = "UTC"))  # keep time if present

# ============================
# LAUNCH failures (flag per launch)
# ============================
LaunchFailures <- Events %>%
  mutate(
    lv_related = grepl("Launcher", spacecraft_event_description, ignore.case = TRUE) |
      grepl("^suborbital launch:", spacecraft_event_description, ignore.case = TRUE),
    satellite_related = grepl("Satellite", spacecraft_event_description, ignore.case = TRUE) &
      !grepl("successfully", spacecraft_event_description, ignore.case = TRUE)
  ) %>%
  filter(lv_related) %>%
  left_join(
    SpaceCraft %>% select(seradata_spacecraft_id, seradata_launch_id, launch_type),
    by = "seradata_spacecraft_id"
  ) %>%
  filter(!is.na(seradata_launch_id), event_date_and_time < Sys.Date(), launch_type == "Launched") %>%
  distinct(seradata_launch_id) %>%
  mutate(failed = TRUE)

# ============================
# Per-launch capability loss summary
# ============================
CapLossByLaunch <- Events %>%
  mutate(
    lv_related = grepl("Launcher", spacecraft_event_description, ignore.case = TRUE) |
      grepl("^suborbital launch:", spacecraft_event_description, ignore.case = TRUE)
  ) %>%
  filter(lv_related) %>%
  left_join(
    SpaceCraft %>% select(seradata_spacecraft_id, seradata_launch_id, launch_type),
    by = "seradata_spacecraft_id"
  ) %>%
  filter(!is.na(seradata_launch_id), event_date_and_time < Sys.Date(), launch_type == "Launched") %>%
  group_by(seradata_launch_id) %>%
  summarise(
    max_capability_loss  = max(capability_loss_percent_fraction, na.rm = TRUE),
    mean_capability_loss = mean(capability_loss_percent_fraction, na.rm = TRUE),
    any_capability_loss  = any(capability_loss_percent_fraction > 0, na.rm = TRUE),
    capability_loss_events = sum(capability_loss_percent_fraction > 0, na.rm = TRUE),
    first_cap_loss_date  = min(event_date_and_time, na.rm = TRUE),
    .groups = "drop"
  )

# ============================
# Keep launcher-related event descriptions
# ============================
LVEventsRaw <- Events %>%
  mutate(
    lv_related = grepl("Launcher", spacecraft_event_description, ignore.case = TRUE) |
      grepl("^suborbital launch:", spacecraft_event_description, ignore.case = TRUE)
  ) %>%
  filter(lv_related) %>%
  left_join(
    SpaceCraft %>% select(seradata_spacecraft_id, seradata_launch_id, launch_type),
    by = "seradata_spacecraft_id"
  ) %>%
  filter(!is.na(seradata_launch_id), event_date_and_time < Sys.Date(), launch_type == "Launched") %>%
  transmute(
    seradata_launch_id,
    event_date_and_time = as.POSIXct(event_date_and_time, tz = "UTC"),
    capability_loss_percent_fraction,
    spacecraft_event_description = str_squish(spacecraft_event_description)
  ) %>%
  arrange(seradata_launch_id, event_date_and_time)

LVEventDescByLaunch <- LVEventsRaw %>%
  group_by(seradata_launch_id) %>%
  summarise(
    lv_event_count = n(),
    first_lv_event_date = min(event_date_and_time, na.rm = TRUE),
    last_lv_event_date  = max(event_date_and_time, na.rm = TRUE),
    first_lv_event_description = spacecraft_event_description[which.min(event_date_and_time)],
    last_lv_event_description  = spacecraft_event_description[which.max(event_date_and_time)],
    lv_event_descriptions = paste(unique(spacecraft_event_description[order(event_date_and_time)]),
                                  collapse = " || "),
    .groups = "drop"
  )

# ============================
# Join flags & capability loss into launch-level table
# ============================
Launches <- Launches %>%
  left_join(LaunchFailures,  by = "seradata_launch_id") %>%
  left_join(CapLossByLaunch, by = "seradata_launch_id") %>%
  left_join(LVEventDescByLaunch, by = "seradata_launch_id") %>%
  mutate(
    failed = ifelse(is.na(failed), FALSE, failed),
    max_capability_loss  = ifelse(is.na(max_capability_loss), 0, max_capability_loss),
    mean_capability_loss = ifelse(is.na(mean_capability_loss), 0, mean_capability_loss),
    any_capability_loss  = ifelse(is.na(any_capability_loss), FALSE, any_capability_loss),
    capability_loss_events = ifelse(is.na(capability_loss_events), 0L, capability_loss_events)
  ) %>%
  filter(launch_type == "Launched")

# ============================
# Create sequence & date fields
# ============================
Launches <- Launches %>%
  mutate(
    launch_date = as.Date(launch_date),
    launch_year = year(launch_date),
    launch_decade = paste0(floor(launch_year / 10) * 10, "s")
  )

group_vars <- c("vehicle_family", "vehicle_type", "vehicle_variant",
                "vehicle_minor_variant", "launch_provider")

for (grp in group_vars) {
  Launches <- Launches %>%
    arrange(.data[[grp]], launch_date) %>%
    group_by(.data[[grp]]) %>%
    mutate(!!paste0("launch_sequence_", grp) := row_number()) %>%
    ungroup()
}

Launches <- Launches %>%
  filter(launch_year >= 2000)

min_year <- min(Launches$launch_year, na.rm = TRUE)
max_year <- year(Sys.Date())
analysis_years <- seq(min_year, max_year)

# ============================
# Function: Launch failure rate summaries (discrete + cumulative)
# ============================
calculate_launch_failure_rates_summary <- function(
    Launches,
    filter_on = NULL,
    group_vars = NULL,
    sequence_group = "vehicle_family",
    caploss_fail_threshold = 0.5
) {
  cat("---- Starting Launch Failure Rates Summary ----\n")
  cat("Grouping by:", if (is.null(group_vars)) "ALL" else paste(group_vars, collapse = ", "), "\n")
  cat("Sequencing by:", sequence_group, "\n")
  cat("Capability-loss threshold for failure:", caploss_fail_threshold, "\n")
  
  # Apply filtering
  if (!is.null(filter_on)) {
    for (colname in names(filter_on)) {
      Launches <- Launches %>% dplyr::filter(.data[[colname]] %in% filter_on[[colname]])
    }
    cat("Applied filters:\n"); print(filter_on)
  }
  
  # Failure flag (parameterized)
  Launches <- Launches %>%
    mutate(
      failed_param = dplyr::case_when(
        "max_capability_loss" %in% names(Launches) & !is.na(max_capability_loss) ~ max_capability_loss >= caploss_fail_threshold,
        TRUE ~ ifelse(is.na(failed), FALSE, failed)
      )
    )
  
  sequence_col <- paste0("launch_sequence_", sequence_group)
  if (!(sequence_col %in% names(Launches))) {
    stop("Expected column '", sequence_col, "' not found in Launches.")
  }
  
  grouping_vars <- if (is.null(group_vars)) sequence_col else c(group_vars, sequence_col)
  
  summary_data <- Launches %>%
    group_by(across(all_of(grouping_vars))) %>%
    summarise(
      total_launches = n(),
      failed_launches = sum(failed_param, na.rm = TRUE),
      discrete_failure_rate = failed_launches / total_launches,
      .groups = "drop"
    ) %>%
    {
      if (is.null(group_vars)) {
        arrange(., .data[[sequence_col]]) %>%
          mutate(
            cumulative_launches = cumsum(total_launches),
            cumulative_failures = cumsum(failed_launches),
            cumulative_failure_rate = cumulative_failures / cumulative_launches
          )
      } else {
        group_by(., across(all_of(group_vars))) %>%
          arrange(.data[[sequence_col]], .by_group = TRUE) %>%
          mutate(
            cumulative_launches = cumsum(total_launches),
            cumulative_failures = cumsum(failed_launches),
            cumulative_failure_rate = cumulative_failures / cumulative_launches
          ) %>%
          ungroup()
      }
    } %>%
    rename(launch_sequence = !!sequence_col)
  
  return(summary_data)
}

# ============================
# Function: Launch-level backing data (+ plots + event table)
# ============================
get_launch_failure_backing_data <- function(
    Launches,
    filter_on = NULL,
    max_launch_sequence = NULL,
    x_axis_group_var = "vehicle_family",
    caploss_fail_threshold = 0.5
) {
  cat("---- Starting Per-Launch Failure Backing Data ----\n")
  cat("Capability-loss threshold for failure:", caploss_fail_threshold, "\n")
  
  group_vars <- c("vehicle_family", "vehicle_type", "vehicle_variant",
                  "vehicle_minor_variant", "launch_provider")
  if (!(x_axis_group_var %in% group_vars)) {
    stop("x_axis_group_var must be one of: ", paste(group_vars, collapse = ", "))
  }
  
  # Apply filters (if any)
  L <- Launches
  if (!is.null(filter_on)) {
    for (colname in names(filter_on)) {
      if (colname %in% names(L)) {
        L <- L %>% dplyr::filter(.data[[colname]] %in% filter_on[[colname]])
      }
    }
  }
  
  # Ensure sequence col
  x_axis_sequence_col <- paste0("launch_sequence_", x_axis_group_var)
  if (!(x_axis_sequence_col %in% names(L))) {
    stop("Expected column '", x_axis_sequence_col, "' not found in Launches. Did you create sequence columns for all group vars?")
  }
  
  # Failure flag
  L <- L %>%
    mutate(
      failed_param = dplyr::case_when(
        "max_capability_loss" %in% names(L) & !is.na(max_capability_loss) ~ max_capability_loss >= caploss_fail_threshold,
        TRUE ~ ifelse(is.na(failed), FALSE, failed)
      ),
      failure_flag = as.integer(failed_param),
      launch_date = as.Date(launch_date)
    )
  
  # Optional cap on sequence
  if (!is.null(max_launch_sequence)) {
    L <- L %>% dplyr::filter(.data[[x_axis_sequence_col]] <= max_launch_sequence)
  }
  
  # Event-level table aligned to filtered launches
  lv_events_backing <- LVEventsRaw %>%
    semi_join(L %>% select(seradata_launch_id, !!x_axis_sequence_col), by = "seradata_launch_id") %>%
    left_join(
      L %>% select(seradata_launch_id, !!x_axis_sequence_col, all_of(x_axis_group_var),
                   launch_date, launch_provider, vehicle_family, vehicle_type, vehicle_variant, vehicle_minor_variant),
      by = "seradata_launch_id"
    ) %>%
    arrange(seradata_launch_id, event_date_and_time)
  
  # Plot: simple per-launch failure flags across sequence
  plot0 <- ggplot2::ggplot(L, aes(x = .data[[x_axis_sequence_col]], y = failure_flag, fill = failed_param)) +
    ggplot2::geom_col() +
    ggplot2::labs(
      title = paste("Launch Failure Indicator (", x_axis_group_var, ")", sep = ""),
      x = paste("Launch Sequence (", x_axis_group_var, ")", sep = ""),
      y = "Failure (1 = yes, 0 = no)",
      fill = "Failed"
    ) +
    ggplot2::theme_minimal()
  
  # Family of cumulative plots by each grouping var
  plot_list <- list()
  for (grp in group_vars) {
    grp_seq <- paste0("launch_sequence_", grp)
    if (!(grp_seq %in% names(L))) next
    
    plot_data <- L %>%
      dplyr::filter(!is.na(.data[[grp_seq]])) %>%
      dplyr::arrange(.data[[grp_seq]])
    
    if (nrow(plot_data) == 0) {
      plot_list[[grp]] <- ggplot2::ggplot() + ggplot2::theme_void() + ggplot2::labs(title = paste("No data for", grp))
      next
    }
    
    cumulative_by_group <- plot_data %>%
      dplyr::group_by(.data[[grp]]) %>%
      dplyr::arrange(.data[[grp_seq]], .by_group = TRUE) %>%
      dplyr::mutate(
        cumulative_failures = cumsum(failure_flag),
        cumulative_launches  = dplyr::row_number(),
        cumulative_failure_rate = cumulative_failures / cumulative_launches,
        sequence_x = .data[[grp_seq]]
      ) %>%
      dplyr::ungroup()
    
    max_seq <- max(cumulative_by_group$sequence_x, na.rm = TRUE)
    avg_cumulative <- cumulative_by_group %>%
      tidyr::complete(.data[[grp]], sequence_x = 1:max_seq) %>%
      dplyr::group_by(sequence_x) %>%
      dplyr::summarise(
        avg_cumulative_failure_rate = mean(cumulative_failure_rate, na.rm = TRUE),
        .groups = "drop"
      )
    
    plot <- ggplot2::ggplot() +
      ggplot2::geom_line(
        data = cumulative_by_group,
        aes(
          x = sequence_x,
          y = cumulative_failure_rate,
          color = .data[[grp]],
          group = .data[[grp]]
        ),
        linewidth = 1, alpha = 0.8
      ) +
      ggplot2::geom_line(
        data = avg_cumulative,
        aes(x = sequence_x, y = avg_cumulative_failure_rate),
        linetype = "dashed", linewidth = 1
      ) +
      ggplot2::labs(
        title = paste("Cumulative Failure Rate by", grp),
        x = paste("Launch Sequence (", grp, ")", sep = ""),
        y = "Cumulative Failure Rate",
        color = grp
      ) +
      ggplot2::scale_y_continuous(limits = c(0, NA)) +
      ggplot2::theme_minimal()
    
    plot_list[[grp]] <- plot
  }
  
  list(
    data = L,                      # per-launch table (includes *_lv_event_* columns)
    plot0_failure_flag = plot0,
    plots_by_group = plot_list,
    lv_events_backing = lv_events_backing  # one row per event with descriptions & context
  )
}

# ============================
# NEW: Function - Event-level backing table only
# ============================
# Produces an event-level table (one row per *launcher-related* event),
# with flexible filtering on the launch table and optional sequence cap.
get_event_level_backing_data <- function(
    Launches,
    x_axis_group_var = "vehicle_family",
    filter_on = NULL,
    max_launch_sequence = NULL
) {
  # validate group var
  allowed <- c("vehicle_family", "vehicle_type", "vehicle_variant",
               "vehicle_minor_variant", "launch_provider")
  stopifnot(x_axis_group_var %in% allowed)
  
  L <- Launches
  if (!is.null(filter_on)) {
    for (colname in names(filter_on)) {
      if (colname %in% names(L)) {
        L <- L %>% dplyr::filter(.data[[colname]] %in% filter_on[[colname]])
      }
    }
  }
  
  seq_col <- paste0("launch_sequence_", x_axis_group_var)
  if (!(seq_col %in% names(L))) {
    stop("Expected column '", seq_col, "' not found in Launches.")
  }
  
  if (!is.null(max_launch_sequence)) {
    L <- L %>% dplyr::filter(.data[[seq_col]] <= max_launch_sequence)
  }
  
  # Build event table
  ev <- LVEventsRaw %>%
    semi_join(L %>% select(seradata_launch_id, !!seq_col), by = "seradata_launch_id") %>%
    left_join(
      L %>% select(seradata_launch_id, !!seq_col, all_of(x_axis_group_var),
                   launch_date, launch_provider, vehicle_family, vehicle_type,
                   vehicle_variant, vehicle_minor_variant, max_capability_loss,
                   mean_capability_loss, any_capability_loss, capability_loss_events,
                   failed),
      by = "seradata_launch_id"
    ) %>%
    arrange(seradata_launch_id, event_date_and_time) %>%
    relocate(seradata_launch_id, !!seq_col, all_of(x_axis_group_var),
             launch_date, launch_provider)
  
  return(ev)
}
