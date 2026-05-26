#' Fully interactive differential expression analysis
#'
#' Assembles a shiny UI to define all of the bits required to perform a
#' differential expression analysis over a predefined set of samples.
#'
#' An interactive differential expression analysis is divided into three
#' steps, each of which provides its own shiny module and interface. The
#' minimal input to this analysis is a pre-defined subset of samples to act on.
#'
#' These steps are:
#'
#' 1. Model matrix definition. The functionality is provided by the
#'    [flm_def()] function, and the shiny interface by the
#'    [flmDefRun()] module.
#' 2. Differential expression analysis. The functionality is
#'    defined by the [fdge()] function, and the shiny interface by the
#'    [fdgeRun()] module.
#' 3. Results display. The interactive display of the results is provided
#'    by the [fdgeView()] module.
#'
#' @rdname fdge-shiny
#' @export
#'
#' @section Interactive Gadget:
#'
#' @examples
#' if (interactive()) {
#'   # run tumor vs normal comparisons vs each, then run compare() on the results
#'   options(facile.log.level.fshine = "trace")
#'   efds <- FacileData::exampleFacileDataSet()
#'   dge.crc <- efds |>
#'     FacileData::filter_samples(indication == "CRC") |>
#'     fdgeGadget(viewer = "pane")
#'   dge.blca <- efds |>
#'     FacileData::filter_samples(indication == "BLCA") |>
#'     fdgeGadget(viewer = "pane")
#'   dge.comp <- compare(dge.crc, dge.blca)
#' }
fdgeGadget <- function(
  x,
  title = "Differential Expression Analysis",
  height = 800,
  width = 1000,
  viewer = "browser",
  ...
) {
  assert_multi_class(x, c("FacileDataStore", "facile_frame"))
  frunGadgetServer(
    fdgeAnalysisServer,
    fdgeAnalysisUI,
    x,
    title = title,
    height = height,
    width = width,
    viewer = viewer,
    ...
  )
}

#' @rdname fdge-shiny
#' @section Analysis Module:
#' Wrapper module to perform and interact with a differential expression result.
#'
#' This module can be embedded within a shiny app, or called from a gadget.
#'
#' @export
#' @return a `ReactiveFacileDgeAnalysisResult`, the output from [fdge()]
fdgeAnalysisServer <- function(id, rfds, ..., debug = FALSE) {
  assert_class(rfds, "ReactiveFacileDataStore")
  shiny::moduleServer(id, function(input, output, session) {
    model <- flmDefRunServer("model", rfds, ..., debug = debug)
    dge <- fdgeRunServer("dge", rfds, model, ..., debug = debug)
    view <- fdgeViewServer(
      "view",
      rfds,
      dge,
      ...,
      feature_selection = session$ns("volcano"),
      sample_selection = session$ns("samples"),
      debug = debug
    )

    # Only show the view UI when there is (at least) a defined model. When
    # done this way, the showSpinner() around the view's output datatable works
    # like a "wait, processing DGE" while it's running.
    observe({
      res. <- req(faro(dge))
      show <- is(res., "FacileDgeAnalysisResult")
      shinyjs::toggleElement("viewbox", condition = show)
    })

    vals <- list(
      main = dge,
      model = model,
      view = view,
      .ns = session$ns
    )
    class(vals) <- c(
      "ReactiveFacileDgeAnalysisResultContainer",
      "ReactiveFacileAnalysisResultContainer"
    )
    vals
  })
}

#' @noRd
#' @export
#' @importFrom shiny
#'   fluidRow
#'   NS
#'   tagList
#'   tags
#'   wellPanel
fdgeAnalysisUI <- function(
  id,
  ...,
  debug = FALSE,
  bs4dash = isTRUE(getOption("facile.bs4dash"))
) {
  ns <- shiny::NS(id)
  box. <- shinydashboard::box
  shiny::tagList(
    shiny::tags$div(
      id = ns("modelbox"),
      box.(
        title = "Model Definition",
        width = 12,
        flmDefRunUI(ns("model"), debug = debug)
      )
    ),
    shiny::tags$div(
      id = ns("dgebox"),
      box.(
        title = "Testing Parameters",
        width = 12,
        fdgeRunUI(ns("dge"), debug = debug)
      )
    ),
    shinyjs::hidden(
      shiny::tags$div(
        id = ns("viewbox"),
        box.(
          title = NULL, # "Testing Results",
          solidHeader = TRUE,
          width = 12,
          fdgeViewUI(ns("view"), debug = debug)
        )
      )
    )
  )
}

# Run ==========================================================================

#' Shiny module to configure and run fdge over a predefined model.
#'
#' @export
#'
#' @param id namespace for module
#' @param model A linear model definition. Can be either an "innert"
#'   `FacileLinearModelDefinition` that is returned from a call to
#'   [flm_def()], or the `ReactiveDGEModelDefinition` object returned
#'   from the [flmDefRun()] module.
#' @param ... passed into [fdge()]
#' @return A list of stuff. `$result` holds the `FacileDgeAnalysisResult`
#'   wrapped in a `reactive()`.
#' @export
fdgeRunServer <- function(
  id,
  rfds,
  model,
  ...,
  debug = FALSE,
  .reactive = TRUE
) {
  assert_class(rfds, "ReactiveFacileDataStore")
  assert_class(model, "FacileLinearModelDefinition")

  shiny::moduleServer(id, function(input, output, session) {
    assay <- FacileShine::assaySelectServer("assay", rfds)
    runopts <- callModule(fdgeRunOptions, "runopts", rfds, model, assay, ...)

    runnable <- reactive({
      initialized(model) && initialized(assay) && initialized(runopts)
    })

    observe({
      shinyjs::toggleState("run", condition = runnable())
    })

    dge <- eventReactive(input$run, {
      req(runnable())
      assay_name. <- assay$selected()

      flm <- unreact(faro(model))

      shinyjs::disable("run")
      result <- shiny::withProgress(
        {
          tryCatch(
            fdge(
              flm,
              assay_name = assay_name.,
              method = runopts$dge_method(),
              with_sample_weights = runopts$sample_weights(),
              treat_lfc = runopts$treat_lfc(),
              filter_universe = runopts$feature_filter$universe()
              # , filter = runopts$feature_filter$method(),
              # filter_min_count = runopts$feature_filter$min_count(),
              # filter_min_total_count = runopts$feature_filter$min_total_count(),
              # filter_min_expr = runopts$feature_filter$min_expr()
            ),
            error = function(e) geterrmessage()
          )
        },
        message = "Performing differential expression"
      )
      if (is.character(result)) {
        shinyWidgets::sendSweetAlert(
          session,
          "Error in differential analysis",
          text = result,
          type = "error"
        )
      }
      shinyjs::enable("run")

      result
    })

    if (debug) {
      output$debug <- shiny::renderText({
        dge. <- req(dge())
        format(dge.)
      })
    }

    vals <- list(
      faro = dge,
      .ns = session$ns
    )

    # Since `model` can be a reactive version of a FacileLinearModelDefinition, I
    # don't know how to get the Ttest or ANOVA state of that model without
    # being in a reactive context and, therefore, appending it to the class
    # of the outgoing result.
    class(vals) <- c(
      "ReactiveFacileDgeAnalysisResult",
      "ReactiveFacileAnalysisResult",
      "FacileDgeAnalysisResult"
    )
    vals
  })
}

#' @noRd
#' @export
fdgeRunUI <- function(id, ..., debug = FALSE) {
  ns <- shiny::NS(id)
  out <- shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        width = 3,
        FacileShine::assaySelectInput(ns("assay"), choices = NULL)
      ),
      shiny::column(
        width = 1,
        shiny::tags$div(
          style = "padding-top: 1.7em",
          fdgeRunOptionsUI(ns("runopts"), width = "300px")
        )
      ),
      shiny::column(
        width = 1,
        shiny::actionButton(ns("run"), "Run", style = "margin-top: 1.7em")
      )
    )
  )

  if (debug) {
    out <- shiny::tagList(
      out,
      shiny::tags$hr(),
      shiny::verbatimTextOutput(ns("debug"), placeholder = TRUE)
    )
  }

  out
}

#' Runs fdge over a model definition created from a shiny gadget.
#'
#' @noRd
#' @export
fdge.ReactiveFacileLinearModelDefinition <- function(
  x,
  assay_name = NULL,
  method = NULL,
  filter = "default",
  with_sample_weights = FALSE,
  treat_lfc = NULL,
  ...
) {
  fdge(
    faro(x),
    assay_name = assay_name,
    method = method,
    filter = filter,
    with_sample_weights = with_sample_weights,
    treat_lfc = treat_lfc,
    ...
  )
}


# View =========================================================================

#' Shiny module that interacts with result of fdgeRun module
#'
#' Provides an interactive view over the result of running the [fdgeRun()]
#' module.
#'
#' @details
#' For t-test results, the volcano plot can display either `-log10(pval)` or
#' `-log10(FDR)` on the y-axis. Volcano cutoff edits recolor points with
#' `plotlyProxy()` instead of rebuilding the plot, and selected feature labels
#' are drawn as a native plotly text trace. The label selector accepts pasted
#' feature lists separated by newlines, commas, tabs, or semicolons, matching
#' the FacileShine feature selector behavior, and labels at most 20 features.
#'
#' @export
#' @param dgeres The result from calling [fdge()], or [fdgeRun()].
fdgeViewServer <- function(
  id,
  rfds,
  dgeres,
  ...,
  feature_subset = NULL,
  feature_selection = NULL,
  sample_selection = NULL,
  debug = FALSE
) {
  assert_class(rfds, "ReactiveFacileDataStore")
  assert_multi_class(
    dgeres,
    c("ReactiveFacileDgeAnalysisResult", "FacileDgeAnalysisResult", "reactive")
  )

  shiny::moduleServer(id, function(input, output, session) {
    # if (!shiny::is.reactive(feature_subset)) {
    #   message("Reactivating")
    #   feature_subset <- shiny::reactive(feature_subset)
    # }

    state <- reactiveValues(
      # store brushed values from volcano plot here so that it can be reset
      # externally. When a new DGE is run, I want to turn off the volcano, and
      # blow out the selection. If we rely on just the reactive nature of
      # event_data("plotly_selected") then the selection would be stuck when
      # user turns off the volcano option
      feature_subset = feature_subset,
      volcano_select = tibble(
        assay_name = character(),
        feature_id = character()
      ),
      boxplot_select = tibble(dataset = character(), sample_id = character())
    )

    if (is.reactive(feature_subset)) {
      observe({
        state$feature_subset <- feature_subset()
      })
    }

    if (is.null(feature_selection)) {
      feature_selection <- session$ns("volcano")
    }
    if (is.null(sample_selection)) {
      sample_selection <- session$ns("samples")
    }

    # The FacileDGEResult object
    dge <- reactive({
      if (is(dgeres, "reactive")) {
        dgeres <- req(dgeres())
      }
      req(initialized(dgeres))
      faro(dgeres)
    })

    # When a new fdge result is produced, we may want to reset a few things.
    # Trigger that UI restting/cleanup work here.
    observeEvent(
      dge(),
      {
        # Hide volcanobox completely if new dge is not a ttest
        shinyjs::toggleElement("volcanobox", condition = is_ttest(dge()))
        # New results should turn off the volcano toggleSwitch if it is a ttest
        shinyWidgets::updateSwitchInput(session, "volcanotoggle", value = FALSE)
      },
      priority = 5
    ) # upping priority so some withProgress things hide quick

    # When the volcano boxplot is turned off (toggle is set to FALSE), nuke
    # any active selection
    observeEvent(
      input$volcanotoggle,
      {
        if (input$volcanotoggle) {
          shinyjs::show("volcanoplotdiv")
        } else {
          state$volcano_select <- tibble(feature_id = character())
          shinyjs::hide("volcanoplotdiv")
        }
      },
      priority = 5
    )

    assay_name. <- reactive(param(req(dge()), "assay_name"))
    samples. <- reactive(samples(req(dge())))
    model. <- reactive(model(req(dge())))
    covariate. <- reactive(param(req(model.()), "covariate"))

    batch_corrected <- reactive({
      mod <- req(model.())
      batch <- param(mod, "batch")
      !is.null(batch)
    })

    # Two versions of the result table are stored:
    # 1. `dge.stats.all`: always the full table; and
    # 2. `dge.stats`: the subset of (1) which corresponds to the currently
    #    selected features in (1) that are brushed from the volcano. If no
    #    brushing is active, then (2) == (1)
    dge.stats.all <- reactive({
      dge. <- req(dge())

      ranked <- result(ranks(dge.))
      if (is_ttest(dge.)) {
        out <- dplyr::select(
          ranked,
          symbol,
          feature_id,
          logFC,
          FDR = padj,
          pval
        )
      } else {
        out <- dplyr::select(ranked, symbol, feature_id, F, FDR = padj, pval)
      }
      if (!is.null(state$feature_subset) && nrow(state$feature_subset) > 0L) {
        out <- dplyr::semi_join(out, state$feature_subset, by = "feature_id")
      }

      out
    })

    observe({
      shinyjs::toggleElement(
        "dlbuttonbox",
        condition = is(dge.stats.all(), "data.frame")
      )
    })

    # Visualization of DGE results -----------------------------------------------

    # Cutoff, y-axis, and label changes use plotlyProxy so the WebGL plot is
    # not rebuilt for every volcano-control edit.
    # TODO: split label-only updates into their own plotlyProxy observer so
    #       label edits do not resend full point y/color vectors.
    # TODO: precompute p-value and FDR y-axis values in volcano_data() so cutoff
    #       and y-axis updates avoid repeated full-vector -log10() work.
    volcano_label_limit <- 20L

    volcano_y_metric <- reactive({
      metric <- input$volcano_y_metric
      if (length(metric) != 1L || !metric %in% c("pval", "FDR")) {
        metric <- "pval"
      }
      metric
    })

    volcano_y_label <- function(metric) {
      if (identical(metric, "FDR")) "-log10(FDR)" else "-log10(pval)"
    }

    volcano_y_values <- function(dat., metric) {
      -log10(dat.[[metric]])
    }

    volcano_feature_names <- function(dat.) {
      labels <- as.character(dat.$symbol)
      missing <- is.na(labels) | !nzchar(labels)
      labels[missing] <- dat.$feature_id[missing]
      labels
    }

    volcano_label_choices <- function(dat.) {
      labels <- volcano_feature_names(dat.)
      duplicate.labels <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
      labels[duplicate.labels] <- paste0(
        labels[duplicate.labels],
        " (",
        dat.$feature_id[duplicate.labels],
        ")"
      )
      stats::setNames(dat.$feature_id, labels)
    }

    volcano_label_data <- function(dat., y.values, selected) {
      if (is.null(selected)) {
        selected <- character()
      }
      selected <- head(selected, volcano_label_limit)
      idx <- match(selected, dat.$feature_id, nomatch = 0L)
      idx <- idx[idx > 0L]
      out <- dat.[idx, , drop = FALSE]
      out$yaxis <- y.values[idx]
      out$volcano_label <- volcano_feature_names(out)
      out$textposition <- ifelse(out$logFC < 0, "middle left", "middle right")
      out
    }

    volcano_data <- reactive({
      dge. <- req(dge())
      req(is_ttest(dge.))
      dat. <- req(dge.stats.all()) ## full stats table
      if (debug) {
        # reduce volcano ds size for testing
        dat. <- bind_rows(head(dat., 100), tail(dat., 100))
        dat. <- distinct(dat, feature_id, .keep_all = TRUE)
      }
      dat.
    })

    volcano_point_colors <- function(dat., y.values, x.cutoff, y.cutoff) {
      colors <- rep("black", nrow(dat.))
      x.cutoff <- suppressWarnings(as.numeric(x.cutoff))
      y.cutoff <- suppressWarnings(as.numeric(y.cutoff))
      has.cutoffs <- length(x.cutoff) == 1L && length(y.cutoff) == 1L &&
        is.finite(x.cutoff) && is.finite(y.cutoff)
      if (has.cutoffs) {
        x.cutoff <- abs(x.cutoff)
        left.idx <- dat.$logFC <= -x.cutoff & y.values >= y.cutoff
        right.idx <- dat.$logFC >= x.cutoff & y.values >= y.cutoff
        colors[left.idx] <- "blue"
        colors[right.idx] <- "red"
      }
      colors
    }

    observeEvent(
      volcano_data(),
      {
        dat. <- req(volcano_data())
        selected <- input$volcano_labels
        if (is.null(selected)) {
          selected <- character()
        }
        selected <- intersect(selected, dat.$feature_id)
        selected <- head(selected, volcano_label_limit)
        shiny::updateSelectizeInput(
          session,
          "volcano_labels",
          choices = volcano_label_choices(dat.),
          selected = selected,
          server = TRUE
        )
      },
      ignoreInit = FALSE
    )

    observeEvent(
      input$volcano_labels,
      {
        selected <- input$volcano_labels
        if (length(selected) <= volcano_label_limit) {
          return()
        }
        selected <- selected[seq_len(volcano_label_limit)]
        shiny::updateSelectizeInput(
          session,
          "volcano_labels",
          selected = selected,
          server = TRUE
        )
        shinyWidgets::sendSweetAlert(
          session,
          title = "Too many volcano labels",
          text = sprintf(
            "Only the first %d selected targets will be labeled.",
            volcano_label_limit
          ),
          type = "warning"
        )
      },
      ignoreNULL = FALSE
    )

    output$volcano <- plotly::renderPlotly({
      plt <- NULL
      show <- input$volcanotoggle
      if (isTRUE(show)) {
        dat. <- req(volcano_data())
        metric <- isolate(volcano_y_metric())
        dat.$yaxis <- volcano_y_values(dat., metric)
        label.dat <- volcano_label_data(
          dat.,
          dat.$yaxis,
          isolate(input$volcano_labels)
        )
        ## use straight plotly - use webgl
        fplot <- FacileViz::fscatterplot(
          dat.,
          c("logFC", "yaxis"),
          xlabel = "logFC",
          ylabel = volcano_y_label(metric),
          width = NULL,
          height = NULL,
          hover = c("symbol", "logFC", "FDR"),
          webgl = TRUE,
          event_source = feature_selection,
          key = "feature_id"
        )
        plt <- plot(fplot)
        plt <- plotly::add_trace(
          plt,
          data = label.dat,
          x = ~logFC,
          y = ~yaxis,
          text = ~volcano_label,
          textposition = ~textposition,
          key = ~feature_id,
          type = "scatter",
          mode = "text",
          inherit = FALSE,
          showlegend = FALSE,
          hoverinfo = "skip",
          textfont = list(size = 11, color = "black")
        )
      }
      plt
    })

    observeEvent(
      {
        list(
          input$volcano_x_cutoff,
          input$volcano_y_cutoff,
          input$volcano_y_metric,
          input$volcano_labels,
          input$volcanotoggle,
          volcano_data()
        )
      },
      {
        req(isTRUE(input$volcanotoggle))
        dat. <- req(volcano_data())
        metric <- volcano_y_metric()
        y.values <- volcano_y_values(dat., metric)
        colors <- volcano_point_colors(
          dat.,
          y.values,
          input$volcano_x_cutoff,
          input$volcano_y_cutoff
        )
        label.dat <- volcano_label_data(dat., y.values, input$volcano_labels)
        proxy <- plotly::plotlyProxy("volcano", session)
        plotly::plotlyProxyInvoke(proxy, "restyle", "y", list(y.values), 0)
        plotly::plotlyProxyInvoke(
          proxy,
          "restyle",
          "marker.color",
          list(colors),
          0
        )
        plotly::plotlyProxyInvoke(
          proxy,
          "restyle",
          "x",
          list(label.dat$logFC),
          1
        )
        plotly::plotlyProxyInvoke(
          proxy,
          "restyle",
          "y",
          list(label.dat$yaxis),
          1
        )
        plotly::plotlyProxyInvoke(
          proxy,
          "restyle",
          "text",
          list(label.dat$volcano_label),
          1
        )
        plotly::plotlyProxyInvoke(
          proxy,
          "restyle",
          "textposition",
          list(label.dat$textposition),
          1
        )
        plotly::plotlyProxyInvoke(
          proxy,
          "relayout",
          list("yaxis.title.text" = volcano_y_label(metric))
        )
      },
      ignoreInit = FALSE
    )

    # Responds to selection events on the volcano plot. If no selection is active,
    # this is NULL, otherwise its the character vector of the "feature_id" values
    # that are brushed in the plot.
    observeEvent(
      {
        plotly::event_data("plotly_selected", source = feature_selection)
      },
      {
        selected <- plotly::event_data(
          "plotly_selected",
          source = feature_selection
        )
        if (is.null(selected)) {
          selected <- character()
        } else {
          selected <- selected$key
          selected <- selected[!is.na(selected) & nzchar(selected)]
        }
        if (!setequal(selected, state$volcano_select$feature_id)) {
          state$volcano_select <- tibble(
            assay_name = rep(assay_name.(), length(selected)),
            feature_id = selected
          )
        }
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    dge.stats <- reactive({
      stats. <- req(dge.stats.all())
      selected <- state$volcano_select
      if (nrow(selected)) {
        stats. <- filter(stats., feature_id %in% selected$feature_id)
      }
      stats.
    })

    # Visualization of selected genes across samples -----------------------------

    # The element in the statistics table that is selected, this will be an
    # assay/feature_id 1-row tibble, or NULL
    selected_result <- reactive({
      out <- input$stats_rows_selected
      aname <- isolate(assay_name.())
      if (!is.null(out)) {
        dat <- req(dge.stats())
        out <- tibble(
          assay = aname,
          feature_id = dat[["feature_id"]][out],
          symbol = dat[["symbol"]][out]
        )
      }
      out
    })

    # Keeps track of whether or not the model and fdge result used a "batch" term.
    # and shows/hides the UI element to view batch-corrected expression data
    # accordingly
    observe({
      enable_toggle <- batch_corrected()
      if (!enable_toggle) {
        shinyWidgets::updateSwitchInput(session, "batch_correct", value = FALSE)
      }
      shinyjs::toggleElement(
        "batch_correct_container",
        condition = enable_toggle
      )
    })

    featureviz <- eventReactive(
      {
        selected_result()
        input$batch_correct
      },
      {
        dge. <- req(dge())
        bc <- batch_corrected() && input$batch_correct
        feature <- req(selected_result())
        viz(dge., feature, event_source = sample_selection, batch_correct = bc)
      }
    )

    output$boxplot <- plotly::renderPlotly({
      # plt <- tryCatch(featureviz(), error = function(e) NULL)
      # if (is.null(plt)) empty_plot() else plot(plt)
      plot(req(featureviz()))
    })

    output$boxplotdl <- shiny::downloadHandler(
      filename = function() {
        feature <- req(selected_result())
        req(nrow(feature) == 1L)
        symbol <- feature$symbol
        name <- "expression"
        if (!is.na(symbol) && !unselected(symbol)) {
          name <- paste(name, symbol, sep = "_")
        }
        name <- paste(name, feature[["feature_id"]], sep = "_")
        if (batch_corrected() && input$batch_correct) {
          name <- paste(name, "batch-corrected", sep = "_")
        }
        paste0(name, ".csv")
      },
      content = function(file) {
        dat <- req(featureviz()) |>
          FacileViz::input_data() |>
          select(dataset, sample_id, feature_id, feature_name, value) |>
          with_sample_covariates()
        write.csv(dat, file, row.names = FALSE)
      }
    )

    # Responds to sample-selection events on the boxplot. If no selection is
    # active, this is NULL, otherwise it's <dataset>__<sample_id>-pastd
    # compound key
    observeEvent(
      {
        plotly::event_data("plotly_selected", source = sample_selection)
      },
      {
        selected <- plotly::event_data(
          "plotly_selected",
          source = sample_selection
        )
        if (is.null(selected)) {
          selected <- tibble(dataset = character(), sample_id = character())
        } else {
          selected <- featureviz() |>
            FacileViz::input_data() |>
            slice(as.integer(selected$key)) |>
            select(dataset, sample_id)
        }
        current <- paste(
          state$boxplot_select$dataset,
          state$boxplot_select$sample_id
        )
        snew <- paste(selected$dataset, selected$sample_id)
        if (!setequal(current, snew)) {
          state$boxplot_select <- selected
        }
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    # Stats Table ----------------------------------------------------------------

    output$statsdl <- shiny::downloadHandler(
      filename = function() {
        res <- req(isolate(dge()))
        test_type <- if (is_ttest(res)) "ttest" else "anova"
        is.selected <- if (nrow(state$volcano_select)) "subset" else "all"
        sprintf(
          "DGE-%s_%s_%s_%s.csv",
          param(res, "method"),
          test_type,
          name(res),
          is.selected
        )
      },
      content = function(file) {
        .fdge <- req(isolate(dge()))
        .result <- req(dge.stats())
        if ("padj" %in% colnames(.result)) {
          .result <- rename(.result, FDR = "padj")
        }
        c.order <- c(
          "symbol",
          "name",
          "feature_id",
          "meta",
          "AveExpr",
          "FDR",
          "pval"
        )
        if (is_ttest(.fdge)) {
          c.order <- c(c.order, "logFC", "CI.L", "CI.R", "B", "t")
        } else {
          c.order <- c(c.order, "F")
        }
        c.order <- c(c.order, "assay")
        c.order <- intersect(c.order, colnames(.result))
        .result <- select(.result, !!c.order)
        write.csv(.result, file, row.names = FALSE)
      }
    )

    output$stats <- DT::renderDT(
      {
        # Triggered when new result comes in
        res <- req(dge())
        dat <- req(dge.stats())
        num.cols <- colnames(dat)[sapply(dat, is.numeric)]

        dtopts <- list(
          deferRender = TRUE,
          scrollY = 600,
          # scroller = TRUE,
          pageLength = 15,
          lengthMenu = c(15, 30, 50)
        )

        dtable <- dat |>
          DT::datatable(
            filter = "top",
            # extensions = "Scroller",
            style = "bootstrap",
            class = "display",
            width = "100%",
            rownames = FALSE,
            selection = list(mode = "single", selected = 1, target = "row"),
            options = dtopts
          ) |>
          DT::formatRound(num.cols, 3)
        dtable
      },
      server = TRUE
    )

    vals <- list(
      x = dge,
      selected_features = reactive(state$volcano_select),
      selected_samples = reactive(state$boxplot_select),
      .ns = session$ns
    )
    vals
  })
}

#' @noRd
#' @export
#' @param rmd set to `TRUE` if you are embedding the widged in a
#'   `runtime: shiny` Rmd.
fdgeViewUI <- function(id, rmd = FALSE, ..., debug = FALSE) {
  ns <- shiny::NS(id)
  box <- shinydashboard::box

  # if (rmd) {
  #   withSpinner <- identity
  # } else {
  #   withSpinner <- function(x) {
  #     shinyWidgets::addSpinner(
  #       x,
  #       spin = getOption("FacileShine.spinner_type"),
  #       color = getOption("FacileShine.spinner_color"))
  #   }
  # }

  volcano.label.selectize.options <- getFromNamespace(
    ".assay_feature_selectize_options",
    "FacileShine"
  )(list(
    maxItems = 20,
    placeholder = "Paste or select up to 20 targets"
  ))

  volcano.box <- shiny::tags$div(
    style = "margin-top: 10px",
    id = ns("volcanobox"),
    box(
      width = 12,
      style = "padding-top: 10px",
      shinyWidgets::switchInput(
        ns("volcanotoggle"),
        size = "mini",
        onLabel = "Yes",
        offLabel = "No",
        value = FALSE,
        inline = TRUE
      ),
      shiny::tags$span("Volcano Plot", style = "font-weight: bold"),
      shiny::tags$div(
        id = ns("volcanoplotdiv"),
        shiny::tags$div(
          style = paste(
            "border: 1px solid #b8c7ce;",
            "border-radius: 4px;",
            "padding: 10px 12px 0;",
            "margin: 10px 0;",
            "background-color: #f9fafb;"
          ),
          shiny::tags$div(
            style = paste(
              "font-weight: bold;",
              "margin-bottom: 8px;",
              "color: #444;"
            ),
            shiny::tags$span(
              "Volcano plot controls"
            ),
            shiny::tags$span(
              style = paste(
                "font-weight: normal;",
                "margin-left: 0.5em;",
                "color: #666;"
              ),
              "for labels and Blue / Red coloring"
            )
          ),
          shiny::fluidRow(
            shiny::column(
              width = 4,
              shinyWidgets::radioGroupButtons(
                ns("volcano_y_metric"),
                "Y-axis",
                choices = c("p-value" = "pval", "FDR" = "FDR"),
                selected = "pval",
                size = "xs",
                justified = TRUE
              )
            ),
            shiny::column(
              width = 8,
              shiny::selectizeInput(
                ns("volcano_labels"),
                "Labels",
                choices = NULL,
                multiple = TRUE,
                options = volcano.label.selectize.options
              ),
              shiny::tags$div(
                id = ns("volcano_labels_feedback"),
                class = "text-muted",
                role = "status",
                style = paste(
                  "display:none;",
                  "margin-top: 0.35em;",
                  "font-size: 0.9em;"
                )
              )
            )
          ),
          shiny::fluidRow(
            shiny::column(
              width = 6,
              shiny::numericInput(
                ns("volcano_x_cutoff"),
                "X cutoff",
                value = NULL,
                min = 0,
                step = 0.1
              )
            ),
            shiny::column(
              width = 6,
              shiny::numericInput(
                ns("volcano_y_cutoff"),
                "Y cutoff",
                value = NULL,
                min = 0,
                step = 0.1
              )
            )
          )
        ),
        shinycssloaders::withSpinner(plotly::plotlyOutput(ns("volcano")))
      )
    )
  )

  boxplot.box <- box(
    width = 12,
    id = ns("boxplotbox"),
    shinyjs::hidden(
      shiny::tags$div(
        id = ns("batch_correct_container"),
        shinyWidgets::switchInput(
          ns("batch_correct"),
          size = "mini",
          onLabel = "Yes",
          offLabel = "No",
          value = TRUE,
          inline = TRUE
        ),
        shiny::tags$span("Batch Correction", style = "font-weight: bold")
      )
    ),
    shinycssloaders::withSpinner({
      shinyjqui::jqui_resizable(plotly::plotlyOutput(ns("boxplot")))
    })
  )

  shiny::fluidRow(
    # Plots Column
    shiny::column(
      width = 5,
      id = ns("vizcolumn"),
      shiny::tags$div(
        style = "margin-top: 150px",
        shiny::tags$p(shiny::HTML("&nbsp;"))
      ),
      boxplot.box,
      shiny::downloadButton(ns("boxplotdl"), "Download Data"),
      volcano.box
    ),
    # Stats Table Column
    shiny::column(
      width = 7,
      id = ns("statscolumn"),
      # style = "padding: 2px; margin: 5px",
      box(
        width = 12,
        id = ns("statbox"),
        title = "Statistics",
        shiny::tags$div(
          id = ns("dlbuttonbox"),
          style = "padding: 0 0 1em 0; float: right;",
          shiny::downloadButton(ns("statsdl"), "Download")
        ),
        shiny::tags$div(style = "clear: right;"),
        shinycssloaders::withSpinner(DT::DTOutput(ns("stats")))
      )
    )
  )
}
