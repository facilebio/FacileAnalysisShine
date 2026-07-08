#' Reusable volcano plot server module
#'
#' Renders a prepared volcano table and returns brushed feature keys. Data
#' preparation and downstream interpretation stay with the caller.
#'
#' @param id Module id.
#' @param data Reactive data frame containing the x-axis, y-metric, and key
#'   columns.
#' @param x Column name for the x-axis value.
#' @param y Named character vector of y-axis metrics.
#' @param key Column name for the selected feature key.
#' @param label_priority Ordered label columns to use before falling back to
#'   `key`.
#' @param hover Columns to include in Plotly hover text.
#' @param event_source Plotly event source.
#' @param active Reactive or logical value controlling whether the plot renders.
#' @param .selected_event Internal reactive override for tests.
#' @param label_limit Maximum number of labeled points.
#' @param width,height,webgl Passed to [FacileAnalysis::fvolcanoPlot()].
#' @return A list with reactive `selected`, `selected_keys`, `plot_data`, and
#'   `label_choices` members.
#'
#' @export
fvolcanoPlotServer <- function(
  id,
  data,
  x = "logFC",
  y = c("p-value" = "pval", "FDR" = "FDR"),
  key = "feature_id",
  label_priority = c("symbol", "feature_id"),
  hover = c("symbol", "logFC", "FDR"),
  event_source = NULL,
  active = shiny::reactive(TRUE),
  .selected_event = NULL,
  label_limit = 20L,
  width = NULL,
  height = NULL,
  webgl = TRUE
) {
  if (!shiny::is.reactive(data)) {
    stop("`data` must be a reactive expression", call. = FALSE)
  }
  if (!shiny::is.reactive(active)) {
    active <- shiny::reactive(isTRUE(active))
  }
  y <- .fvolcano_shiny_y_choices(y)
  checkmate::assert_string(x)
  checkmate::assert_string(key)
  checkmate::assert_character(label_priority, min.len = 1L)
  checkmate::assert_count(label_limit, positive = TRUE)

  shiny::moduleServer(id, function(input, output, session) {
    if (is.null(event_source)) {
      event_source <- session$ns("selection")
    }
    selected_event <- .selected_event
    if (is.null(selected_event)) {
      selected_event <- shiny::reactive({
        plotly::event_data("plotly_selected", source = event_source)
      })
    } else if (!shiny::is.reactive(selected_event)) {
      stop("`.selected_event` must be a reactive expression", call. = FALSE)
    }

    selected_keys <- shiny::reactiveVal(character())

    plot_data <- shiny::reactive({
      dat <- shiny::req(data())
      .fvolcano_shiny_require_columns(dat, c(x, unname(y), key))
      dat
    })

    y_metric <- shiny::reactive({
      .fvolcano_shiny_y_metric(input$y_metric, y)
    })

    label_choices <- shiny::reactive({
      FacileAnalysis::fvolcanoLabelChoices(
        plot_data(),
        label_priority = label_priority,
        key = key
      )
    })

    selected <- shiny::reactive({
      selected_keys()
    })

    shiny::observeEvent(
      plot_data(),
      {
        dat <- shiny::req(plot_data())
        keep <- input$labels
        if (is.null(keep)) {
          keep <- character()
        }
        keep <- intersect(keep, as.character(dat[[key]]))
        keep <- utils::head(keep, label_limit)
        current <- intersect(selected_keys(), as.character(dat[[key]]))
        if (!setequal(current, selected_keys())) {
          selected_keys(current)
        }
        shiny::updateSelectizeInput(
          session,
          "labels",
          choices = label_choices(),
          selected = keep,
          server = TRUE
        )
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(
      input$labels,
      {
        keep <- input$labels
        if (length(keep) <= label_limit) {
          return()
        }
        keep <- keep[seq_len(label_limit)]
        shiny::updateSelectizeInput(
          session,
          "labels",
          selected = keep,
          server = TRUE
        )
        shinyWidgets::sendSweetAlert(
          session,
          title = "Too many volcano labels",
          text = sprintf(
            "Only the first %d selected targets will be labeled.",
            label_limit
          ),
          type = "warning"
        )
      },
      ignoreNULL = FALSE
    )

    shiny::observeEvent(
      active(),
      {
        if (!isTRUE(active()) && length(selected_keys())) {
          selected_keys(character())
        }
      },
      ignoreInit = FALSE
    )

    output$plot <- plotly::renderPlotly({
      shiny::req(isTRUE(active()))
      dat <- shiny::req(plot_data())
      FacileAnalysis::fvolcanoPlot(
        dat,
        x = x,
        y = y_metric(),
        key = key,
        labels = input$labels,
        label_priority = label_priority,
        hover = hover,
        event_source = event_source,
        label_limit = label_limit,
        x_cutoff = input$x_cutoff,
        y_cutoff = input$y_cutoff,
        width = width,
        height = height,
        webgl = webgl
      )
    })

    shiny::observeEvent(
      selected_event(),
      {
        shiny::req(isTRUE(active()))
        next_keys <- .fvolcano_shiny_selected_keys(selected_event())
        if (!setequal(next_keys, selected_keys())) {
          selected_keys(next_keys)
        }
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    vals <- list(
      selected = selected,
      selected_keys = selected,
      plot_data = plot_data,
      label_choices = label_choices,
      .ns = session$ns
    )
    class(vals) <- c("FVolcanoPlot", "ReactiveFacileViz")
    vals
  })
}

#' Reusable volcano plot UI module
#'
#' Provides y-axis metric, label, cutoff, and Plotly output controls for
#' [fvolcanoPlotServer()].
#'
#' @param id Module id.
#' @param y Named character vector of y-axis metrics.
#' @param label_limit Maximum number of labeled points.
#' @return A Shiny tag list.
#'
#' @export
fvolcanoPlotUI <- function(
  id,
  y = c("p-value" = "pval", "FDR" = "FDR"),
  label_limit = 20L
) {
  ns <- shiny::NS(id)
  y <- .fvolcano_shiny_y_choices(y)
  label.selectize.options <- FacileShine::multiValueSelectizeOptions(list(
    maxItems = label_limit,
    placeholder = sprintf("Paste or select up to %d targets", label_limit)
  ))
  controls.style <- paste(
    "border: 1px solid #b8c7ce;",
    "border-radius: 4px;",
    "padding: 10px 12px 0;",
    "margin: 10px 0;",
    "background-color: #f9fafb;"
  )
  controls.subtitle.style <- paste(
    "font-weight: normal;",
    "margin-left: 0.5em;",
    "color: #666;"
  )
  feedback.style <- paste(
    "display:none;",
    "margin-top: 0.35em;",
    "font-size: 0.9em;"
  )

  shiny::tagList(
    shiny::tags$div(
      style = controls.style,
      shiny::tags$div(
        style = "font-weight: bold; margin-bottom: 8px; color: #444;",
        shiny::tags$span("Volcano plot controls"),
        shiny::tags$span(
          style = controls.subtitle.style,
          "for labels and Blue / Red coloring"
        )
      ),
      shiny::fluidRow(
        shiny::column(
          width = 4,
          shinyWidgets::radioGroupButtons(
            ns("y_metric"),
            "Y-axis",
            choices = y,
            selected = unname(y)[1L],
            size = "xs",
            justified = TRUE
          )
        ),
        shiny::column(
          width = 8,
          shiny::selectizeInput(
            ns("labels"),
            "Labels",
            choices = NULL,
            multiple = TRUE,
            options = label.selectize.options
          ),
          shiny::tags$div(
            id = ns("labels_feedback"),
            class = "text-muted",
            role = "status",
            style = feedback.style
          )
        )
      ),
      shiny::fluidRow(
        shiny::column(
          width = 6,
          shiny::numericInput(
            ns("x_cutoff"),
            "X cutoff",
            value = NULL,
            min = 0,
            step = 0.1
          )
        ),
        shiny::column(
          width = 6,
          shiny::numericInput(
            ns("y_cutoff"),
            "Y cutoff",
            value = NULL,
            min = 0,
            step = 0.1
          )
        )
      )
    ),
    shinycssloaders::withSpinner(plotly::plotlyOutput(ns("plot")))
  )
}

.fvolcano_shiny_y_choices <- function(y) {
  checkmate::assert_character(y, min.len = 1L, any.missing = FALSE)
  if (is.null(names(y))) {
    names(y) <- y
  }
  y
}

.fvolcano_shiny_y_metric <- function(metric, y) {
  y <- .fvolcano_shiny_y_choices(y)
  if (length(metric) != 1L || !metric %in% unname(y)) {
    metric <- unname(y)[1L]
  }
  metric
}

.fvolcano_shiny_selected_keys <- function(selected) {
  if (is.null(selected)) {
    return(character())
  }
  selected <- selected$key
  selected <- selected[!is.na(selected) & nzchar(selected)]
  as.character(selected)
}

.fvolcano_shiny_require_columns <- function(dat, cols) {
  missing <- setdiff(cols, colnames(dat))
  if (length(missing)) {
    stop(
      sprintf(
        "Volcano data is missing required columns: %s",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(dat)
}
