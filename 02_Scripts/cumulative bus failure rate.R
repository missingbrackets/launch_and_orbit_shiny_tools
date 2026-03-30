library(dplyr)
library(lubridate)
library(janitor)
library(tidyr)
library(rlang)
library(fidelistools)

sql_query = "
SELECT 
    e.[Seradata Spacecraft ID],
    e.[Bus Type],
    e.[Bus Family],
    e.[Bus Manufacturer],
    [Launch Date],
    Bucket_Start_Age,
    s.[Spacecraft Status],
    e.[Orbit Category],
    Type_Sequence_Number,
    Family_Sequence_Number,
    Manufacturer_Sequence_Number,
    SUM(e.[Capability Loss (percent fraction)]) AS [Capability Lost],
    CASE WHEN SUM(e.[Capability Loss (percent fraction)]) > 0 THEN 1 ELSE 0 END AS Failure,
    CASE WHEN  SUM(e.[Capability Loss (percent fraction)]) >= 1 THEN 1 ELSE 0 END AS Total_Failure,
    AVG(Cum_Capability_Lost_EOY) AS Cum_Capability_Lost_EOY
FROM SpaceTrax_Data.dbo.Orbit_Spacecraft_Events_Exposure_v e
LEFT JOIN (SELECT *,
    ROW_NUMBER() OVER (partition by [Bus Type] order by [Launch Date] asc) AS Type_Sequence_Number,
    ROW_NUMBER() OVER (partition by [Bus Family] order by [Launch Date] asc) AS Family_Sequence_Number,
    ROW_NUMBER() OVER (partition by [Bus Manufacturer] order by [Launch Date] asc) AS Manufacturer_Sequence_Number
 FROM SpaceTrax_Data.dbo.tbl_SpaceCraft) s ON e.[Seradata Spacecraft ID] = s.[Seradata Spacecraft ID]
GROUP BY e.[Seradata Spacecraft ID],
    e.[Bus Type],
    e.[Bus Family],
    e.[Bus Manufacturer],
    [Launch Date],
    Bucket_Start_Age,
    e.[Orbit Category],
    s.[Spacecraft Status],
    Type_Sequence_Number,
    Family_Sequence_Number,
    Manufacturer_Sequence_Number
"


# Pull data from SQL and clean names
temp <- fidelistools::fidelisSqlQuery(
  serverName = "Lon-sqlp-v005",
  database   = "SpaceTrax_Data",
  query      = sql_query
) %>%
  janitor::clean_names() %>%
  replace_na(list(capability_lost = 0))

# Function to calculate the summary for any grouping variable
calculate_capability_loss_summary <- function(data, group_var, cutoff_date = NULL) {
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(rlang)
  
  group_var <- enquo(group_var)  # Tidy eval
  
  # Add end_loss_date and filter by cutoff_date if provided
  data <- data %>%
    mutate(
      launch_date   = as.Date(launch_date),
      end_loss_date = launch_date + days(365)
    ) %>%
    {
      if (!is.null(cutoff_date)) {
        filter(., launch_date >= as.Date(cutoff_date))
      } else {
        .
      }
    }
  
  # Generate quarter-end dates
  quarter_dates <- seq.Date(
    from = floor_date(min(data$launch_date), unit = "quarter"),
    to   = ceiling_date(max(data$end_loss_date), unit = "quarter"),
    by   = "quarter"
  ) - days(1)
  
  # Cross join unique group values with quarter dates
  cross_data <- crossing(
    group_val  = data %>% distinct(!!group_var) %>% pull(),
    as_at_date = quarter_dates
  ) %>%
    rename(!!quo_name(group_var) := group_val)
  
  # Join, filter, and summarise
  result <- cross_data %>%
    left_join(data, by = quo_name(group_var)) %>%
    filter(end_loss_date <= as_at_date) %>%
    group_by(!!group_var, as_at_date) %>%
    summarise(
      cumulative_failures        = sum(capability_lost > 0, na.rm = TRUE),
      cumulative_capability_lost = sum(capability_lost, na.rm = TRUE),
      exposure_years             = n(),
      capability_loss_rate       = ifelse(exposure_years > 0,
                                          cumulative_capability_lost / exposure_years,
                                          NA_real_),
      .groups = "drop"
    )
  
  return(result)
}





bus_type_grouping <- calculate_capability_loss_summary(temp, bus_type, cutoff_date = "2000-01-01")
bus_family_grouping <- calculate_capability_loss_summary(temp, bus_family, cutoff_date = "2000-01-01")
bus_manufacturer_grouping <- calculate_capability_loss_summary(temp, bus_manufacturer, cutoff_date = "2000-01-01")

# EXCEL ------------------------------------------------------------------------
fidelisXlSaveSheet(
  "T:/Actuarial/Pricing/Aviation_Aerospace/Space/Model_Development/042025 Launch & Orbit Re-rate/01_Data/Orbit_historical_rates.xlsx",
  "bus_type",
  bus_type_grouping
)

fidelisXlSaveSheet(
  "T:/Actuarial/Pricing/Aviation_Aerospace/Space/Model_Development/042025 Launch & Orbit Re-rate/01_Data/Orbit_historical_rates.xlsx",
  "bus_family",
  bus_family_grouping
)

fidelisXlSaveSheet(
  "T:/Actuarial/Pricing/Aviation_Aerospace/Space/Model_Development/042025 Launch & Orbit Re-rate/01_Data/Orbit_historical_rates.xlsx",
  "bus_manufacturer",
  bus_manufacturer_grouping
)
