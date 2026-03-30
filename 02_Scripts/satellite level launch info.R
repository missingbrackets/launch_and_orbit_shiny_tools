# Create satellite-level table of launch losses
SatelliteLaunchLosses <- Events %>%
  filter(grepl("^(launch:|suborbital launch:)", spacecraft_event_description, ignore.case = TRUE)) %>%
  left_join(
    SpaceCraft %>% select(
      seradata_spacecraft_id,
      seradata_launch_id,
      launch_date,
      launch_provider,
      vehicle_family,
      vehicle_type,
      bus_type,
      bus_manufacturer,
      orbit_category
    ),
    by = "seradata_spacecraft_id"
  ) %>%
  filter(!is.na(seradata_launch_id), event_date_and_time < today()) %>%
  select(
    seradata_spacecraft_id,
    seradata_launch_id,
    event_date_and_time,
    capability_loss_percent = capability_loss_percent_fraction,
    spacecraft_event_description,
    launch_date,
    launch_provider,
    vehicle_family,
    vehicle_type,
    bus_type,
    bus_manufacturer,
    orbit_category
  )


# Load Event data to detect launch-related failures
Events <- fidelisSqlQueryNoSql(
  server = "Lon-sqlp-v005",
  database = "SpaceTrax_Data",
  table = "[dbo].[tbl_Events]"
) %>%
  filter(`Capability Loss (percent fraction)` > 0.5) %>%
  clean_names()