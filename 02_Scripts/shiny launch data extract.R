library(shiny)
library(shinyFiles)
library(dplyr)
library(ggplot2)
library(DT)

build_filter_on <- function(df, key, vals) {
  # ignore empty filter
  if (is.null(vals) || !nzchar(key) || !(key %in% names(df))) return(NULL)
  
  col <- df[[key]]
  if (is.numeric(col)) {
    vals <- suppressWarnings(as.numeric(vals))
    vals <- vals[!is.na(vals)]
  } else if (inherits(col, "Date")) {
    vals <- as.Date(vals)
  } else if (is.factor(col)) {
    vals <- as.character(vals)
  }
  if (length(vals) == 0) return(NULL)
  setNames(list(vals), key)
}

ui <- fluidPage(
  titlePanel("Launch Failure Analysis"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "group_var",
        "Group by:",
        choices = c(
          "All (no grouping)" = "",
          "vehicle_family", "vehicle_type", "vehicle_variant", "vehicle_minor_variant",
          "launch_provider", "launch_provider_country", "launch_year", "launch_decade"
        ),
        selected = ""
      ),
      selectInput(
        "sequence_var",
        "Sequence by:",
        choices = c("vehicle_family", "vehicle_type", "vehicle_variant", "vehicle_minor_variant", "launch_provider"),
        selected = "vehicle_family"
      ),
      selectizeInput(
        "filter_group_var",
        "Filter Variable:",
        choices = c(
          "vehicle_family", "vehicle_type", "vehicle_variant", "vehicle_minor_variant",
          "launch_provider", "launch_provider_country", "launch_year", "launch_decade"
        )
      ),
      selectizeInput(
        "filter_values", "Filter values:",
        choices = NULL, multiple = TRUE, options = list(placeholder = "Pick values…")
      ),
      numericInput("max_seq", "Max Launch Sequence (optional):", value = NA, min = 1),
      numericInput(
        "fail_min",
        "Failure rate minimum (capability loss ≥ …):",
        value = 0.5, min = 0, max = 1, step = 0.05
      ),
      verbatimTextOutput("chosen_path"),
      actionButton("run_btn", "Run Analysis"),
      downloadButton("download_data", "Download Filtered Data"),
      downloadButton("download_summary", "Download Summary Data"),
      downloadButton("download_event_data", "Download Event Data"),   # NEW
      actionButton("save_to_path", "Save Filtered Data to File"),
      selectInput(
        "x_axis_group_var",
        "X-axis Group Variable:",
        choices = c("vehicle_family", "vehicle_type", "vehicle_variant", "vehicle_minor_variant", "launch_provider"),
        selected = "vehicle_family"
      ),
      selectInput(
        "plot_group_var",
        "Cumulative Failure Plot:",
        choices = c("vehicle_family", "vehicle_type", "vehicle_variant", "vehicle_minor_variant", "launch_provider"),
        selected = "vehicle_family"
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Launches Table", DTOutput("launch_table")),
        tabPanel("Event-Level Table", DTOutput("event_table")),     # NEW
        tabPanel("Failure Indicator Plot", plotOutput("plot0")),
        tabPanel("Cumulative Failure Plot", plotOutput("plot1")),
        tabPanel("Summary Table", DTOutput("summary_table"))
      )
    )
  )
)


server <- function(input, output, session) {
  
  selected_file_path <- reactiveVal()
  reactive_launches <- reactiveVal()
  
  observe({
    source("T:/Actuarial/Pricing/Space/03_Pricing/05_Tools/Seradata Shiny Tools/02_Scripts/Analysis Functions Launch.R")
    if (exists("Launches", inherits = TRUE)) {
      launch_data <- get("Launches")
      reactive_launches(launch_data)
    } else {
      stop("Launches not found in sourced script.")
    }
  })
  
  observeEvent(input$filter_group_var, {
    df <- reactive_launches()
    req(df)
    colname <- input$filter_group_var
    vec <- df[[colname]]
    
    if (is.factor(vec)) vec <- as.character(vec)
    if (inherits(vec, "Date")) vec <- as.character(vec)
    if (is.list(vec)) vec <- unlist(vec, use.names = FALSE)
    
    vec <- unique(vec)
    vec <- vec[!is.na(vec)]
    vec <- vec[order(vec)]
    
    updateSelectizeInput(session, "filter_values", choices = unname(vec), server = TRUE)
  })
  
  observeEvent(input$save_file, {
    fileinfo <- parseSavePath(volumes, input$save_file)
    if (nrow(fileinfo) > 0) {
      selected_file_path(as.character(fileinfo$datapath))
    }
  })
  
  output$chosen_path <- renderText({
    req(input$save_file)
    parsed <- parseSavePath(volumes, input$save_file)
    if (nrow(parsed) > 0) {
      return(paste("Selected file:", parsed$datapath))
    } else {
      return("No file selected.")
    }
  })
  
  filtered_results <- eventReactive(input$run_btn, {
    req(reactive_launches())
    filter_on <- build_filter_on(reactive_launches(), input$filter_group_var, input$filter_values)
    
    get_launch_failure_backing_data(
      Launches = reactive_launches(),
      filter_on = filter_on,
      max_launch_sequence = ifelse(is.na(input$max_seq), NULL, input$max_seq),
      x_axis_group_var = input$x_axis_group_var,
      caploss_fail_threshold = ifelse(is.na(input$fail_min), 0.5, input$fail_min)
    )
  })
  
  filtered_summary <- eventReactive(input$run_btn, {
    req(reactive_launches())
    group_var <- if (input$group_var == "") NULL else input$group_var
    filter_on <- list()
    if (!is.null(input$filter_values) && length(input$filter_values) > 0 && input$filter_group_var != "") {
      filter_on[[input$filter_group_var]] <- input$filter_values
    }
    
    calculate_launch_failure_rates_summary(
      Launches = reactive_launches(),
      filter_on = filter_on,
      group_vars = group_var,
      sequence_group = ifelse(input$sequence_var == "", NULL, input$sequence_var),
      caploss_fail_threshold = ifelse(is.na(input$fail_min), 0.5, input$fail_min)
    )
  })
  
  output$launch_table <- renderDT({
    req(filtered_results())
    datatable(filtered_results()$data, options = list(pageLength = 20), filter = 'top')
  })
  
  output$event_table <- renderDT({                                # NEW
    req(filtered_results())
    datatable(filtered_results()$lv_events_backing,
              options = list(pageLength = 20),
              filter = 'top')
  })
  
  output$plot0 <- renderPlot({
    req(filtered_results())
    filtered_results()$plot0_failure_flag
  })
  
  output$plot1 <- renderPlot({
    req(filtered_results())
    filtered_results()$plots_by_group[[input$plot_group_var]]
  })
  
  output$summary_table <- renderDT({
    req(filtered_summary())
    datatable(
      filtered_summary(),
      options = list(pageLength = 20),
      filter = 'top'  
    )
  })
  
  output$download_data <- downloadHandler(
    filename = function() paste0("launch_failure_data_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_results()$data, file, row.names = FALSE)
  )
  
  output$download_summary <- downloadHandler(
    filename = function() paste0("launch_summary_data_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_summary(), file, row.names = FALSE)
  )
  
  output$download_event_data <- downloadHandler(                  # NEW
    filename = function() paste0("event_level_data_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered_results()$lv_events_backing, file, row.names = FALSE)
  )
  
  observeEvent(input$save_to_path, {
    req(selected_file_path(), filtered_results())
    tryCatch({
      write.csv(filtered_results()$data, selected_file_path(), row.names = FALSE)
      showNotification("Data successfully saved!", type = "message")
    }, error = function(e) {
      showNotification(paste("Error saving file:", e$message), type = "error")
    })
  })
}

shinyApp(ui, server)
