library(ggplot2)

results <- get_spacecraft_loss_backing_data(
  SpaceCraft,
  Events,
  filter_on = NULL, #= list(bus_manufacturer = "Boeing Satellite Systems Inc."),
  life_time_range = c(0, 50),
  life_time_range_cat = "year",
  max_launch_sequence = 500
)

backingdata <- results$data

print(results$plot0)  # Loss per spacecraft
print(results$plot1_loss_frequency_over_time)
print(results$plot2_avg_severity_over_time)


freq_summary <- calculate_loss_probabilities_summary(
  SpaceCraft,
  Events,
  filter_on = NULL,
  group_vars = c("bus_manufacturer"),
  life_time_range = c(12, 24),
  life_time_range_cat = "month"
)

print(freq_summary)

severity_summary <- calculate_spacecraft_loss_severity_summary(
  SpaceCraft,
  Events,
  filter_on = NULL,
  group_vars = c("bus_manufacturer"),
  life_time_range = c(12, 24),
  life_time_range_cat = "month"
)

severity_ecdf <- calculate_loss_severity_ecdf(
  SpaceCraft,
  Events,
  filter_on = list(orbit_category = "MEO"),
  group_vars = c("orbit_category"),
  life_time_range = c(0, 16),
  life_time_range_cat = "month",
  bin_width = 0.1
)

## Export to Excel
file_path ="T:/Actuarial/Pricing/Aviation_Aerospace/Space/Pricing_Cases/2025/2025_06_11 SES mPower MP09-MP10/Pricing Data.xlsx"

fidelisXlSaveSheet(
  file_path = file_path,
  sheet_name = "backingdata",
  dat = backingdata
)

fidelisXlSaveSheet(
  file_path = file_path,
  sheet_name = "freq summary - orbit cat",
  dat = freq_summary
)

fidelisXlSaveSheet(
  file_path = file_path,
  sheet_name = "sev summary - orbit cat",
  dat = severity_summary
)

fidelisXlSaveSheet(
  file_path = file_path,
  sheet_name = "sev ecdf - orbit cat",
  dat = severity_ecdf
)


fidelisXlSaveSheet(
  file_path = file_path,
  sheet_name = "backingdataall",
  dat = backingdata
)
