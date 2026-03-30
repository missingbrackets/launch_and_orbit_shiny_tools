library(shiny)
library(dplyr)
library(ggplot2)

# Source the revised functions
source("T:/Actuarial/Pricing/Space/03_Pricing/05_Tools/Seradata Shiny Tools/02_Scripts/Analysis Functions SpaceCraft v0.2.R")

ui <- fluidPage(
  tags$style(HTML("
    details > summary { cursor: pointer; font-weight: 600; }
    details .advanced-slider { margin-top: 8px; }
    .meta { font-size: 12px; color: #444; margin-bottom: 8px; }
  ")),
  titlePanel("Spacecraft Loss Analysis"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("group_var", "Group By:",
                  choices = c("bus_type", "bus_family", "bus_manufacturer",
                              "orbit_category", "bus_manufacturer_country"),
                  selected = "bus_type"),
      selectInput("lifetime_unit", "Life Time Unit:", choices = c("year", "month"), selected = "year"),
      
      # Main slider + collapsible advanced options
      sliderInput("lifetime_range", "Life Time Range:", min = 0, max = 30, value = c(0, 5), step = 0.5),
      tags$details(
        tags$summary("Advanced slider options"),
        div(class = "advanced-slider",
            selectInput("slider_step", "Slider Step:", choices = c("0.5" = 0.5, "0.1" = 0.1), selected = 0.5),
            fluidRow(
              column(6, numericInput("lifetime_min", "Override Min (float ok):", value = 0, min = 0, max = 30, step = 0.1)),
              column(6, numericInput("lifetime_max", "Override Max (float ok):", value = 5, min = 0, max = 30, step = 0.1))
            ),
            helpText("If an override is empty/invalid, the current slider value is used. Values clamped to 0–15.")
        )
      ),
      
      # Multi-field filters (AND logic across fields)
      tags$details(
        open = TRUE,
        tags$summary("Filters"),
        selectInput("filter_bus_type", "Bus Type:", choices = NULL, multiple = TRUE, selectize = TRUE),
        selectInput("filter_bus_family", "Bus Family:", choices = NULL, multiple = TRUE, selectize = TRUE),
        selectInput("filter_bus_manufacturer", "Bus Manufacturer:", choices = NULL, multiple = TRUE, selectize = TRUE),
        selectInput("filter_orbit_category", "Orbit Category:", choices = NULL, multiple = TRUE, selectize = TRUE),
        selectInput("filter_bus_manufacturer_country", "Bus Manufacturer Country:", choices = NULL, multiple = TRUE, selectize = TRUE),
        selectInput("filter_num_humans", "Number Of Humans Carried:", choices = NULL, multiple = TRUE, selectize = TRUE),
        selectInput("filter_is_active", "Is Active:", choices = c("Active" = "TRUE", "Inactive" = "FALSE"),
                    multiple = TRUE, selectize = TRUE),
        sliderInput("filter_design_life_years", "Design Life (years):", min = 0, max = 30, value = c(0, 30), step = 0.5)
        
      ),
      
      selectInput("analysis_type", "Analysis Type:",
                  choices = c("Frequency Summary" = "frequency",
                              "Severity Summary" = "severity",
                              "Loss Severity ECDF" = "severity_ecdf",
                              "Relative Timing ECDF" = "timing_ecdf",
                              "Backing Data Plots" = "backing_data")),
      actionButton("run", "Run Analysis")
    ),
    
    mainPanel(
      uiOutput("currentMeta"),
      conditionalPanel(
        condition = "input.analysis_type != 'backing_data'",
        dataTableOutput("summaryTable")
      ),
      conditionalPanel(
        condition = "input.analysis_type == 'backing_data'",
        tabsetPanel(
          tabPanel("Plots",
                   plotOutput("plot0"),
                   plotOutput("plot1"),
                   plotOutput("plot2")
          ),
          tabPanel("Backing Data",
                   downloadButton("downloadBackingCSV", "Download Backing Data (CSV)"),
                   br(), br(),
                   dataTableOutput("backingDataTable")
          ),
          tabPanel("Event-Level Table",
                   downloadButton("downloadEventCSV", "Download Event-Level Table (CSV)"),
                   br(), br(),
                   dataTableOutput("eventTable"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  # ---------- Helpers ----------
  coalesce_num <- function(x, fallback) {
    x_num <- suppressWarnings(as.numeric(x))
    if (is.null(x) || is.na(x_num) || is.infinite(x_num)) fallback else x_num
  }
  
  # ---  ---
  `%||%` <- function(a, b) if (is.null(a)) b else a
  uniq_non_na <- function(x) sort(unique(x[!is.na(x)]))
  
  
  # Populate filter choices from data (once at start)
  # --- initialize only the top-level (manufacturer) choices ---
  observe({
    updateSelectInput(session, "filter_bus_manufacturer",
                      choices = uniq_non_na(SpaceCraft$bus_manufacturer), selected = character(0))
    updateSelectInput(session, "filter_bus_family",
                      choices = uniq_non_na(SpaceCraft$bus_family), selected = character(0))
    updateSelectInput(session, "filter_bus_type",
                      choices = uniq_non_na(SpaceCraft$bus_type), selected = character(0))
    
    # NEW filters:
    updateSelectInput(session, "filter_orbit_category",
                      choices = uniq_non_na(SpaceCraft$orbit_category), selected = character(0))
    updateSelectInput(session, "filter_bus_manufacturer_country",
                      choices = uniq_non_na(SpaceCraft$bus_manufacturer_country), selected = character(0))
    updateSelectInput(session, "filter_num_humans",
                      choices = uniq_non_na(SpaceCraft$number_of_humans_carried), selected = character(0))
    
    # Set a sensible max for design life (years) from the data, defaulting to 30 if missing
    DAYS_PER_YEAR_LOCAL <- 365.25
    dl_days <- suppressWarnings(as.numeric(SpaceCraft$design_life_days))
    dl_yrs_max <- if (any(is.finite(dl_days))) ceiling(max(dl_days, na.rm = TRUE) / DAYS_PER_YEAR_LOCAL) else 30
    dl_yrs_max <- max(1, min(60, dl_yrs_max))  # clamp 1–60
    updateSliderInput(session, "filter_design_life_years",
                      min = 0, max = dl_yrs_max, value = c(0, dl_yrs_max), step = 0.5)
  })
  
  
  # Manufacturer ONLY restricts FAMILY (if any manufacturer is selected).
  # TYPE should NOT be restricted by manufacturer directly.
  observeEvent(input$filter_bus_manufacturer, ignoreInit = TRUE, {
    manu_sel <- input$filter_bus_manufacturer %||% character(0)
    
    # FAMILY choices
    fam_choices <- if (length(manu_sel) > 0) {
      SpaceCraft %>% dplyr::filter(bus_manufacturer %in% manu_sel) %>% dplyr::pull(bus_family) %>% uniq_non_na()
    } else {
      uniq_non_na(SpaceCraft$bus_family)
    }
    fam_selected <- intersect(input$filter_bus_family %||% character(0), fam_choices)
    updateSelectInput(session, "filter_bus_family", choices = fam_choices, selected = fam_selected)
    
    # TYPE is restricted ONLY by FAMILY (not by manufacturer)
    type_choices <- if (length(fam_selected) > 0) {
      SpaceCraft %>% dplyr::filter(bus_family %in% fam_selected) %>% dplyr::pull(bus_type) %>% uniq_non_na()
    } else {
      uniq_non_na(SpaceCraft$bus_type)
    }
    type_selected <- intersect(input$filter_bus_type %||% character(0), type_choices)
    updateSelectInput(session, "filter_bus_type", choices = type_choices, selected = type_selected)
  })
  
  # FAMILY ONLY restricts TYPE (if any family is selected). Manufacturer is ignored here.
  observeEvent(input$filter_bus_family, ignoreInit = TRUE, {
    fam_sel <- input$filter_bus_family %||% character(0)
    
    type_choices <- if (length(fam_sel) > 0) {
      SpaceCraft %>% dplyr::filter(bus_family %in% fam_sel) %>% dplyr::pull(bus_type) %>% uniq_non_na()
    } else {
      uniq_non_na(SpaceCraft$bus_type)
    }
    type_selected <- intersect(input$filter_bus_type %||% character(0), type_choices)
    updateSelectInput(session, "filter_bus_type", choices = type_choices, selected = type_selected)
  })
  
  # Build a reactive filter list (AND across non-empty fields)
  filter_on <- reactive({
    DAYS_PER_YEAR_LOCAL <- 365.25
    lst <- list()
    
    # Existing
    if (!is.null(input$filter_bus_type) && length(input$filter_bus_type) > 0)
      lst$bus_type <- input$filter_bus_type
    if (!is.null(input$filter_bus_family) && length(input$filter_bus_family) > 0)
      lst$bus_family <- input$filter_bus_family
    if (!is.null(input$filter_bus_manufacturer) && length(input$filter_bus_manufacturer) > 0)
      lst$bus_manufacturer <- input$filter_bus_manufacturer
    
    # NEW categorical filters
    if (!is.null(input$filter_orbit_category) && length(input$filter_orbit_category) > 0)
      lst$orbit_category <- input$filter_orbit_category
    if (!is.null(input$filter_bus_manufacturer_country) && length(input$filter_bus_manufacturer_country) > 0)
      lst$bus_manufacturer_country <- input$filter_bus_manufacturer_country
    
    # NEW boolean (convert "TRUE"/"FALSE" strings to logical)
    if (!is.null(input$filter_is_active) && length(input$filter_is_active) > 0) {
      lst$is_active <- as.logical(input$filter_is_active)
    }
    
    # NEW numeric (discrete multi-select)
    if (!is.null(input$filter_num_humans) && length(input$filter_num_humans) > 0) {
      lst$number_of_humans_carried <- suppressWarnings(as.numeric(input$filter_num_humans))
    }
    
    # NEW numeric range (years -> days)
    if (!is.null(input$filter_design_life_years) && length(input$filter_design_life_years) == 2) {
      rng_years <- as.numeric(input$filter_design_life_years)
      rng_days  <- rng_years * DAYS_PER_YEAR_LOCAL
      lst$design_life_days <- list(range = c(rng_days[1], rng_days[2]))
    }
    
    if (length(lst) == 0) NULL else lst
  })
  
  
  # ---------- Slider step sync ----------
  observeEvent(input$slider_step, ignoreInit = TRUE, {
    updateSliderInput(session, "lifetime_range", step = as.numeric(input$slider_step))
  })
  
  # ---------- Slider <-> overrides sync (NULL-safe) ----------
  observeEvent(input$lifetime_range, ignoreInit = TRUE, {
    rng <- input$lifetime_range
    if (is.null(rng) || length(rng) != 2) return()
    minv <- max(rng[1], 0); maxv <- min(rng[2], 15)
    if (!isTRUE(all.equal(input$lifetime_min, minv))) updateNumericInput(session, "lifetime_min", value = minv)
    if (!isTRUE(all.equal(input$lifetime_max, maxv))) updateNumericInput(session, "lifetime_max", value = maxv)
  })
  observeEvent(list(input$lifetime_min, input$lifetime_max), ignoreInit = TRUE, {
    cur <- input$lifetime_range; if (is.null(cur) || length(cur) != 2) return()
    min_raw <- coalesce_num(input$lifetime_min, cur[1])
    max_raw <- coalesce_num(input$lifetime_max, cur[2])
    minv <- max(0, min(15, min_raw)); maxv <- max(0, min(15, max_raw))
    if (minv > maxv) { tmp <- minv; minv <- maxv; maxv <- tmp }
    if (!isTRUE(all.equal(cur, c(minv, maxv)))) updateSliderInput(session, "lifetime_range", value = c(minv, maxv))
    if (!isTRUE(all.equal(input$lifetime_min, minv))) updateNumericInput(session, "lifetime_min", value = minv)
    if (!isTRUE(all.equal(input$lifetime_max, maxv))) updateNumericInput(session, "lifetime_max", value = maxv)
  })
  
  # ---------- Click-to-run bundle for summary analyses ----------
  filtered_data <- eventReactive(input$run, {
    list(
      filter_on      = filter_on(),
      group_vars     = input$group_var,
      lifetime_range = input$lifetime_range,
      lifetime_unit  = input$lifetime_unit
    )
  })
  
  # ---------- Meta line in UI ----------
  output$currentMeta <- renderUI({
    fr <- input$lifetime_range
    f_type  <- if (is.null(input$filter_bus_type) || length(input$filter_bus_type) == 0) "(none)" else paste(input$filter_bus_type, collapse = "; ")
    f_fam   <- if (is.null(input$filter_bus_family) || length(input$filter_bus_family) == 0) "(none)" else paste(input$filter_bus_family, collapse = "; ")
    f_manu  <- if (is.null(input$filter_bus_manufacturer) || length(input$filter_bus_manufacturer) == 0) "(none)" else paste(input$filter_bus_manufacturer, collapse = "; ")
    div(class = "meta",
        paste0("Analysis: ", input$analysis_type,
               " | Group by: ", input$group_var,
               " | Lifetime (", input$lifetime_unit, "): ", fr[1], "–", fr[2],
               " | Bus Type: ", f_type,
               " | Bus Family: ", f_fam,
               " | Bus Manufacturer: ", f_manu)
    )
  })
  
  # ---------- Summary table ----------
  output$summaryTable <- renderDataTable({
    req(filtered_data())
    fd <- filtered_data()
    switch(input$analysis_type,
           frequency = calculate_loss_probabilities_summary(
             SpaceCraft, Events,
             filter_on           = fd$filter_on,
             group_vars          = fd$group_vars,
             life_time_range     = fd$lifetime_range,
             life_time_range_cat = fd$lifetime_unit
           ),
           severity = calculate_spacecraft_loss_severity_summary(
             SpaceCraft, Events,
             filter_on           = fd$filter_on,
             group_vars          = fd$group_vars,
             life_time_range     = fd$lifetime_range,
             life_time_range_cat = fd$lifetime_unit
           ),
           severity_ecdf = calculate_loss_severity_ecdf(
             SpaceCraft, Events,
             filter_on           = fd$filter_on,
             group_vars          = fd$group_vars,
             life_time_range     = fd$lifetime_range,
             life_time_range_cat = fd$lifetime_unit
           ),
           timing_ecdf = calculate_relative_event_ecdf(
             SpaceCraft, Events,
             group_vars = fd$group_vars,
             bin_width  = 0.1
           )
    )
  })
  
  # ---------- Backing data (reacts immediately to filters) ----------
  backing_result <- reactive({
    req(input$analysis_type == "backing_data")
    get_spacecraft_loss_backing_data(
      SpaceCraft, Events,
      filter_on           = filter_on(),      # <-- proper reactive dependency
      sequence_group      = input$group_var,
      life_time_range     = input$lifetime_range,
      life_time_range_cat = input$lifetime_unit
    )
  })
  
  output$plot0 <- renderPlot({ req(input$analysis_type == "backing_data"); backing_result()$plot0 })
  output$plot1 <- renderPlot({ req(input$analysis_type == "backing_data"); backing_result()$plot1_loss_frequency_over_time })
  output$plot2 <- renderPlot({ req(input$analysis_type == "backing_data"); backing_result()$plot2_avg_severity_over_time })
  output$backingDataTable <- renderDataTable({ req(input$analysis_type == "backing_data"); backing_result()$data })
  output$eventTable       <- renderDataTable({ req(input$analysis_type == "backing_data"); backing_result()$events_detailed })
  
  # ---------- CSV metadata ----------
  meta_lines <- function() {
    fr <- input$lifetime_range
    f <- function(v) if (is.null(v) || length(v) == 0) "(none)" else paste(v, collapse = "; ")
    c(
      "# Spacecraft Loss Analysis export",
      paste0("# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
      paste0("# Analysis type: ", input$analysis_type),
      paste0("# Group by: ", input$group_var),
      paste0("# Life time unit: ", input$lifetime_unit),
      paste0("# Life time range: ", fr[1], " to ", fr[2]),
      paste0("# Filters - bus_type: ", f(input$filter_bus_type)),
      paste0("#           bus_family: ", f(input$filter_bus_family)),
      paste0("#           bus_manufacturer: ", f(input$filter_bus_manufacturer)),
      paste0("#           orbit_category: ", f(input$filter_orbit_category)),
      paste0("#           bus_manufacturer_country: ", f(input$filter_bus_manufacturer_country)),
      paste0("#           is_active: ", f(input$filter_is_active)),
      paste0("#           number_of_humans_carried: ", f(input$filter_num_humans)),
      paste0("#           design_life_years: ",
             if (is.null(input$filter_design_life_years)) "(none)"
             else paste(input$filter_design_life_years, collapse = " to ")),
      ""  # blank line
    )
  }
  
  output$downloadBackingCSV <- downloadHandler(
    filename = function() paste0("backing_data_", Sys.Date(), ".csv"),
    content = function(file) {
      req(backing_result())
      con <- file(file, open = "wt", encoding = "UTF-8"); on.exit(close(con), add = TRUE)
      writeLines(meta_lines(), con, useBytes = TRUE)
      write.csv(backing_result()$data, con, row.names = FALSE)
    }
  )
  output$downloadEventCSV <- downloadHandler(
    filename = function() paste0("event_level_table_", Sys.Date(), ".csv"),
    content = function(file) {
      req(backing_result())
      con <- file(file, open = "wt", encoding = "UTF-8"); on.exit(close(con), add = TRUE)
      writeLines(meta_lines(), con, useBytes = TRUE)
      write.csv(backing_result()$events_detailed, con, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
