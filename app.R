library(shiny)
library(Synth)

ui <- fluidPage(
  titlePanel("Synthetic Control Helper"),
  sidebarLayout(
    sidebarPanel(
      fileInput(
        inputId = "data_file",
        label = "Upload panel CSV",
        accept = c(".csv")
      ),
      selectInput(
        inputId = "unit_var",
        label = "Unit ID variable",
        choices = NULL
      ),
      selectInput(
        inputId = "time_var",
        label = "Time variable",
        choices = NULL
      ),
      selectInput(
        inputId = "outcome_var",
        label = "Outcome variable",
        choices = NULL
      ),
      selectInput(
        inputId = "treat_var",
        label = "Treatment indicator variable",
        choices = NULL
      ),
      selectizeInput(
        inputId = "predictor_vars",
        label = "Predictor variables",
        choices = NULL,
        multiple = TRUE
      ),
      selectInput(
        inputId = "predictor_op",
        label = "Predictor operation (predictors.op)",
        choices = c("mean", "median", "sum"),
        selected = "mean"
      ),
      selectizeInput(
        inputId = "treated_unit",
        label = "Treated unit",
        choices = NULL,
        options = list(create = TRUE, placeholder = "Select or type a treated unit")
      ),
      numericInput(
        inputId = "treat_year",
        label = "Treatment year",
        value = NA
      )
    ),
    mainPanel(
      wellPanel(
        h4("What each input means"),
        tags$ul(
          tags$li(tags$b("Unit ID:"), " column with unit identifiers (e.g., statefip)."),
          tags$li(tags$b("Time:"), " time variable (e.g., year). Converted to numeric for Synth."),
          tags$li(tags$b("Outcome:"), " dependent variable to match and plot."),
          tags$li(tags$b("Treatment indicator:"), " optional 0/1 indicator to auto-suggest treated unit."),
          tags$li(tags$b("Predictor variables:"), " covariates to balance (predictors)."),
          tags$li(tags$b("Predictor operation:"), " how predictors are aggregated (predictors.op)."),
          tags$li(tags$b("Treated unit:"), " choose or type the treated unit ID (treatment.identifier)."),
          tags$li(tags$b("Treatment year:"), " first treated period; pre-period is before this.")
        )
      ),
      h4("Preview of uploaded data"),
      tableOutput("data_preview"),
      h4("Status"),
      verbatimTextOutput("status"),
      h4("Treated vs Synthetic"),
      plotOutput("path_plot"),
      h4("Gap (Treated - Synthetic)"),
      plotOutput("gap_plot")
    )
  )
)

server <- function(input, output, session) {
  uploaded_data <- reactive({
    req(input$data_file)
    tryCatch(
      read.csv(input$data_file$datapath, stringsAsFactors = FALSE),
      error = function(e) {
        showNotification("Could not read the CSV. Please check the file.", type = "error")
        NULL
      }
    )
  })

  observeEvent(uploaded_data(), {
    data <- uploaded_data()
    cols <- names(data)
    updateSelectInput(session, "unit_var", choices = cols)
    updateSelectInput(session, "time_var", choices = cols)
    updateSelectInput(session, "outcome_var", choices = cols)
    updateSelectInput(session, "treat_var", choices = c("Select indicator (optional)" = "", cols))
    updateSelectizeInput(session, "predictor_vars", choices = cols, server = TRUE)
    updateSelectizeInput(session, "treated_unit", choices = character(0), server = TRUE)

    if (!is.null(input$time_var) && input$time_var %in% cols) {
      time_vals <- data[[input$time_var]]
      if (is.numeric(time_vals)) {
        updateNumericInput(
          session,
          "treat_year",
          min = min(time_vals, na.rm = TRUE),
          max = max(time_vals, na.rm = TRUE),
          value = min(time_vals, na.rm = TRUE)
        )
      }
    }
  })

  observeEvent(list(uploaded_data(), input$unit_var, input$treat_var), {
    data <- uploaded_data()
    req(data, input$unit_var)
    if (!input$unit_var %in% names(data)) {
      return()
    }

    treated_units <- character(0)
    if (!is.null(input$treat_var) && nzchar(input$treat_var) && input$treat_var %in% names(data)) {
      treat_vals <- data[[input$treat_var]]
      treat_numeric <- suppressWarnings(as.numeric(as.character(treat_vals)))
      treat_rows <- (!is.na(treat_vals) & treat_vals == TRUE) |
        (!is.na(treat_numeric) & treat_numeric > 0.5)
      treated_units <- unique(data[[input$unit_var]][treat_rows])
      treated_units <- treated_units[!is.na(treated_units)]

      if (length(treated_units) == 0) {
        showNotification(
          "No treated units detected (indicator has no 1s). Select treated unit manually.",
          type = "warning"
        )
      }
    }

    if (length(treated_units) == 0) {
      treated_units <- sort(unique(data[[input$unit_var]]))
    }

    updateSelectizeInput(
      session,
      "treated_unit",
      choices = sort(treated_units),
      selected = if (length(treated_units) > 0) treated_units[1] else NULL
    )
  })

  observeEvent(list(uploaded_data(), input$time_var), {
    data <- uploaded_data()
    req(data, input$time_var)
    if (!input$time_var %in% names(data)) {
      return()
    }
    time_vals <- suppressWarnings(as.numeric(as.character(data[[input$time_var]])))
    if (!all(is.na(time_vals))) {
      updateNumericInput(
        session,
        "treat_year",
        min = min(time_vals, na.rm = TRUE),
        max = max(time_vals, na.rm = TRUE),
        value = min(time_vals, na.rm = TRUE)
      )
    }
  })

  dataprep_out <- reactive({
    data <- uploaded_data()
    req(
      data,
      input$unit_var,
      input$time_var,
      input$outcome_var,
      input$treated_unit,
      input$predictor_op,
      !is.na(input$treat_year),
      length(input$predictor_vars) > 0
    )

    treat_var <- if (!is.null(input$treat_var) && nzchar(input$treat_var)) {
      input$treat_var
    } else {
      NULL
    }
    required_cols <- c(
      input$unit_var,
      input$time_var,
      input$outcome_var,
      input$predictor_vars,
      treat_var
    )
    if (!all(required_cols %in% names(data))) {
      return(NULL)
    }

    df <- data
    time_numeric <- suppressWarnings(as.numeric(as.character(df[[input$time_var]])))
    if (all(is.na(time_numeric))) {
      showNotification("Time variable could not be converted to numeric.", type = "error")
      return(NULL)
    }
    if (any(is.na(time_numeric) & !is.na(df[[input$time_var]]))) {
      showNotification("Some time values could not be converted to numeric.", type = "warning")
    }
    df[[input$time_var]] <- time_numeric
    df <- df[!is.na(df[[input$time_var]]), , drop = FALSE]
    if (!nrow(df)) {
      showNotification("No rows remain after removing invalid time values.", type = "error")
      return(NULL)
    }

    unit_vals <- df[[input$unit_var]]
    unit_is_numeric <- is.numeric(unit_vals)
    normalize_units <- function(x) {
      if (unit_is_numeric) {
        suppressWarnings(as.numeric(as.character(x)))
      } else {
        as.character(x)
      }
    }

    treated_id <- if (unit_is_numeric) {
      suppressWarnings(as.numeric(input$treated_unit))
    } else {
      as.character(input$treated_unit)
    }

    unit_vals_norm <- normalize_units(unit_vals)
    panel_tab <- table(unit_vals_norm, df[[input$time_var]])
    complete_units <- rownames(panel_tab)[rowSums(panel_tab == 0) == 0]
    complete_units <- normalize_units(complete_units)

    if (!length(complete_units)) {
      showNotification("No units have observations for every time period.", type = "error")
      return(NULL)
    }

    if (!treated_id %in% complete_units) {
      showNotification(
        "Selected treated unit is missing time periods. Fix the data or choose another unit.",
        type = "error"
      )
      return(NULL)
    }

    incomplete_controls <- setdiff(unique(unit_vals_norm), complete_units)
    if (length(incomplete_controls) > 0) {
      showNotification(
        sprintf("Dropping %d control unit(s) missing time periods.", length(incomplete_controls)),
        type = "message"
      )
    }

    keep_rows <- unit_vals_norm %in% complete_units
    df <- df[keep_rows, , drop = FALSE]
    unit_vals <- df[[input$unit_var]]

    control_ids <- setdiff(unique(unit_vals), treated_id)
    if (!length(control_ids)) {
      showNotification("Need at least one control unit after balancing the panel.", type = "error")
      return(NULL)
    }

    time_all <- sort(unique(df[[input$time_var]]))
    if (length(time_all) < 2) {
      showNotification("Need at least two distinct time periods.", type = "error")
      return(NULL)
    }

    earliest_time <- min(time_all)
    latest_time <- max(time_all)
    treat_year_use <- input$treat_year
    if (is.na(treat_year_use)) {
      treat_year_use <- earliest_time + 1
    }
    if (treat_year_use <= earliest_time) {
      treat_year_use <- earliest_time + 1
      showNotification(
        sprintf("Treatment year must be after %s. Adjusted automatically.", earliest_time),
        type = "warning"
      )
    }
    if (treat_year_use > latest_time) {
      treat_year_use <- latest_time
      showNotification(
        sprintf("Treatment year capped at %s (latest available).", latest_time),
        type = "warning"
      )
    }
    if (!identical(treat_year_use, input$treat_year)) {
      updateNumericInput(session, "treat_year", value = treat_year_use)
    }

    time_pre <- time_all[time_all < treat_year_use]
    time_post <- time_all[time_all >= treat_year_use]
    if (!length(time_pre) || !length(time_post)) {
      showNotification("Choose a treatment year with both pre and post periods.", type = "error")
      return(NULL)
    }

    dp <- tryCatch(
      Synth::dataprep(
        foo = df,
        dependent = input$outcome_var,
        unit.variable = input$unit_var,
        time.variable = input$time_var,
        treatment.identifier = treated_id,
        controls.identifier = control_ids,
        time.predictors.prior = time_pre,
        time.optimize.ssr = time_pre,
        time.plot = time_all,
        predictors = input$predictor_vars,
        predictors.op = input$predictor_op
      ),
      error = function(e) {
        showNotification(
          paste("dataprep failed:", e$message),
          type = "error"
        )
        NULL
      }
    )

    if (is.null(dp)) {
      return(NULL)
    }

    attr(dp, "meta") <- list(
      treated_id = treated_id,
      control_ids = control_ids,
      time_all = time_all,
      time_pre = time_pre,
      time_post = time_post,
      treat_year = treat_year_use
    )

    dp
  })

  sc_res <- reactive({
    dp <- dataprep_out()
    validate(need(!is.null(dp), "Please prepare data first."))
    tryCatch(
      Synth::synth(dataprep.out = dp),
      error = function(e) {
        showNotification(
          paste("Synth estimation failed:", e$message),
          type = "error"
        )
        NULL
      }
    )
  })

  output$data_preview <- renderTable({
    data <- uploaded_data()
    validate(need(!is.null(data), "Upload a CSV to see the preview."))
    head(data)
  })

  output$status <- renderText({
    if (is.null(input$data_file)) {
      "Waiting for a CSV upload."
    } else if (is.null(uploaded_data())) {
      "File uploaded, but failed to read."
    } else {
      "File uploaded and read successfully."
    }
  })

  output$path_plot <- renderPlot({
    dp <- dataprep_out()
    sc <- sc_res()
    validate(
      need(!is.null(dp), "Prepare data to view plot."),
      need(!is.null(sc), "Run synthetic control to view plot.")
    )
    Synth::path.plot(
      synth.res = sc,
      dataprep.res = dp,
      Main = "Treated vs Synthetic",
      Ylab = input$outcome_var,
      Xlab = input$time_var
    )
    dp_meta <- attr(dp, "meta")
    if (!is.null(dp_meta$treat_year)) {
      abline(v = dp_meta$treat_year, lty = 2, col = "red")
    }
  })

  output$gap_plot <- renderPlot({
    dp <- dataprep_out()
    sc <- sc_res()
    validate(
      need(!is.null(dp), "Prepare data to view plot."),
      need(!is.null(sc), "Run synthetic control to view plot.")
    )
    Synth::gaps.plot(
      synth.res = sc,
      dataprep.res = dp,
      Main = "Gap (Treated - Synthetic)",
      Ylab = "Outcome gap",
      Xlab = input$time_var
    )
    dp_meta <- attr(dp, "meta")
    if (!is.null(dp_meta$treat_year)) {
      abline(v = dp_meta$treat_year, lty = 2, col = "red")
    }
  })
}

shinyApp(ui, server)
