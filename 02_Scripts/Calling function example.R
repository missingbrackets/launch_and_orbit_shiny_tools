result <- get_launch_failure_backing_data(
    Launches,
    filter_on = list(vehicle_type = c("ANGARA 1", "ANGARA A5", "ROCKOT", "SOYUZ 2-1V", "SOYUZ 2, ST", "SOYUZ FG", "STRELA")),
    max_launch_sequence = 50,
    x_axis_group_var = "vehicle_type"
)

result$plots_by_group$vehicle_type
