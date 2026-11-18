#' graphs UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @import plotly dplyr
mod_graphs_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    title = "Graphs",
    fluidRow(column(width = 12, h2(textOutput(ns("heading"))))),
    uiOutput(ns("data_settings_ui")),
    hr(),
    fluidRow(
      column(
        width = 2,
        sliderInput(
          ns("sampleSize"),
          "Plot sample size (n)",
          min = 1,
          max = 1,
          value = 1,
          step = 1,
          round = 0
        ),
        radioButtons(
          ns("sampleType"),
          "Plot Sample Type",
          choices = list("Random n" = "random", "First n" = "first")
        ),
        numericInput(ns("sampleSeed"), "Sample seed", value = 1),
        selectInput(ns("x_axis"), "X- Axis", c()),
        selectInput(ns("y_axis"), "Y- Axis", c()),
        selectInput(ns("types_of_charts"), "Type Of Chart", c()),
        selectInput(ns("color"), "Color", c())
      ),
      column(width = 10, plotlyOutput(ns("plot")))
    )
  )
}

#' graphs Server Functions
#'
#' @noRd 
mod_graphs_server <- function(input, output, session, conn) {
  ns <- session$ns
  
  table_info <- reactiveValues(
    total_rows = NULL,
    number_rows = 1000,
    offset = 0,
    raw_df = NULL,
    not_numeric = NULL
  )
  
  observeEvent(table_info$raw_df, {
    if (!is.null(table_info$raw_df) && nrow(table_info$raw_df) > 0) {
      df <- table_info$raw_df
      
      updateSliderInput(
        session,
        inputId = "sampleSize",
        "Plot sample size (n)",
        min = 1,
        max = nrow(df),
        value = min(1000, nrow(df)),
        step = max(1, floor(nrow(df) / 50))
      )
      
      updateSelectInput(session, inputId = "x_axis", choices = names(df))
      
      default_y <- if (length(names(df)) >= 2) names(df)[[2]] else "None"
      updateSelectInput(
        session,
        inputId = "y_axis",
        choices = c("None", names(df)),
        selected = default_y
      )
    }
  })
  
  output$heading <- renderText({
    paste0("Viewing Table - ", conn$active_table)
  })
  
  output$data_settings_ui <- renderUI({
    req(table_info$total_rows)
    fluidRow(
      column(
        width = 4,
        numericInput(
          inputId = ns("change_rows_fetched"),
          label = "Number of rows to Plot:",
          value = ifelse(table_info$total_rows <= 1000, table_info$total_rows, 1000),
          min = 1
        ),
        actionButton(
          inputId = ns("confirm_change_rows_fetched"),
          label = "Confirm"
        )
      ),
      column(
        width = 4,
        numericInput(
          inputId = ns("fetch_offset"),
          label = "Plot from row number: ",
          value = 1,
          min = 1
        ),
        actionButton(
          inputId = ns("confirm_fetch_offset"),
          label = "Confirm"
        )
      )
    )
  })
  
  observeEvent(input$confirm_change_rows_fetched, {
    tryCatch({
      req(input$change_rows_fetched)
      table_info$number_rows <- input$change_rows_fetched
      withProgress(message = "Processing", expr = {
        data <- RSQLite::dbGetQuery(
          conn$active_db,
          data_fetch_query(
            conn$active_table,
            table_info$number_rows,
            table_info$offset
          )
        )
        table_info$raw_df <- data
        table_info$not_numeric <- sapply(names(table_info$raw_df), function(x) !is.numeric(table_info$raw_df[[x]]))
      })
    }, error = function(err) {
      showNotification(ui = "Please specify a valid value first.", duration = 3, type = "error")
    })
  })
  
  observeEvent(input$confirm_fetch_offset, {
    tryCatch({
      req(input$fetch_offset)
      table_info$offset <- input$fetch_offset - 1
      withProgress(message = "Processing", expr = {
        data <- RSQLite::dbGetQuery(
          conn$active_db,
          data_fetch_query(
            conn$active_table,
            table_info$number_rows,
            table_info$offset
          )
        )
        table_info$raw_df <- data
        table_info$not_numeric <- sapply(names(table_info$raw_df), function(x) !is.numeric(table_info$raw_df[[x]]))
      })
    }, error = function(err) {
      showNotification(ui = "Please specify a valid value first.", duration = 3, type = "error")
    })
  })
  
  observeEvent(conn$active_table, {
    if (conn$active_table != "") {
      withProgress(message = "Processing", expr = {
        data <- RSQLite::dbGetQuery(
          conn$active_db,
          data_fetch_query(
            conn$active_table,
            table_info$number_rows,
            table_info$offset
          )
        )
        table_info$raw_df <- data
        table_info$not_numeric <- sapply(names(table_info$raw_df), function(x) !is.numeric(table_info$raw_df[[x]]))
      })
      table_info$total_rows <- as.integer(RSQLite::dbGetQuery(conn$active_db, total_rows_query(conn$active_table)))
    } else {
      table_info$raw_df <- NULL
    }
  })
  
  idx <- reactive({
    req(table_info$raw_df, input$sampleSize)
    n_available <- nrow(table_info$raw_df)
    sample_n <- min(input$sampleSize, n_available)
    
    if (input$sampleType == "first") {
      1:sample_n
    } else {
      set.seed(input$sampleSeed)
      sample(n_available, sample_n)
    }
  })
  
  df <- reactive({
    req(table_info$raw_df)
    table_info$raw_df[idx(), , drop = FALSE]
  })
  
  plot_type <- reactive({
    if (!is.null(table_info$raw_df) && !is.null(input$x_axis) && input$x_axis != "" && !is.null(input$y_axis)) {
      if (input$y_axis != "None") {
        is.numeric(table_info$raw_df[[input$x_axis]]) + is.numeric(table_info$raw_df[[input$y_axis]])
      } else {
        -1
      }
    } else {
      -2
    }
  })
  
  observeEvent(plot_type(), {
    if (!is.null(table_info$raw_df)) {
      if (plot_type() == 2) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("scatter"))
        updateSelectInput(session, inputId = "color", choices = c("None", names(table_info$raw_df)[table_info$not_numeric]))
      } else if (plot_type() == 1) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("box", "bar"))
        updateSelectInput(session, inputId = "color", choices = c("None"))
      } else if (plot_type() == 0) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("heatmap"))
        updateSelectInput(session, inputId = "color", choices = c("None"))
      } else if (plot_type() == -1) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("bar", "pie"))
        updateSelectInput(session, inputId = "color", choices = c("None"))
      }
    }
  }, ignoreNULL = TRUE, ignoreInit = TRUE)
  
  output$plot <- renderPlotly({
    req(table_info$raw_df, input$x_axis, input$y_axis, input$types_of_charts)
    current_df <- df()
    req(nrow(current_df) > 0, input$x_axis %in% names(current_df))
    
    x_data <- current_df[[input$x_axis]]
    y_data <- if (input$y_axis != "None" && input$y_axis %in% names(current_df)) current_df[[input$y_axis]] else NULL
    color_data <- if (!is.null(input$color) && input$color != "None" && input$color %in% names(current_df)) current_df[[input$color]] else NULL
    
    if (plot_type() == 2) {
      plot_ly(height = 500) %>%
        add_trace(
          x = x_data,
          y = y_data,
          type = 'scatter',
          mode = 'markers',
          showlegend = FALSE,
          color = color_data
        ) %>%
        layout(
          xaxis = list(title = input$x_axis),
          yaxis = list(title = input$y_axis)
        )
    } else if (plot_type() == 1) {
      plot_ly(
        height = 500,
        y = y_data,
        x = x_data,
        type = input$types_of_charts,
        showlegend = FALSE,
        boxpoints = "all",
        color = color_data
      ) %>%
        layout(
          xaxis = list(title = input$x_axis),
          yaxis = list(title = input$y_axis)
        )
    } else if (plot_type() == 0) {
      temp_df <- current_df %>%
        group_by(across(all_of(c(input$x_axis, input$y_axis)))) %>%
        summarise(count = n(), .groups = "drop")
      
      plot_ly(height = 500) %>%
        add_trace(
          x = temp_df[[input$x_axis]],
          y = temp_df[[input$y_axis]],
          type = 'heatmap',
          z = temp_df$count
        ) %>%
        layout(
          margin = list(l = 120),
          xaxis = list(title = input$x_axis),
          yaxis = list(title = input$y_axis)
        )
    } else if (plot_type() == -1) {
      temp_df <- current_df %>%
        group_by(across(all_of(input$x_axis))) %>%
        summarise(count = n(), .groups = "drop")
      
      if (input$types_of_charts == "bar") {
        plot_ly(height = 500) %>%
          add_trace(x = temp_df[[input$x_axis]], y = temp_df$count, type = "bar") %>%
          layout(
            xaxis = list(title = input$x_axis),
            yaxis = list(title = "Freq")
          )
      } else if (input$types_of_charts == "pie") {
        plot_ly(
          labels = temp_df[[input$x_axis]],
          values = temp_df$count,
          type = 'pie',
          height = 500
        )
      }
    }
  })
}
