test_that("fdgeViewUI keeps volcano wrapper and delegates plot controls", {
  ui <- fdgeViewUI("view")
  html <- paste(as.character(ui), collapse = "\n")

  expect_match(html, "view-volcanobox", fixed = TRUE)
  expect_match(html, "view-volcanotoggle", fixed = TRUE)
  expect_match(html, "view-volcanoplotdiv", fixed = TRUE)
  expect_match(html, "view-volcano-y_metric", fixed = TRUE)
  expect_match(html, "view-volcano-labels", fixed = TRUE)
  expect_match(html, "view-volcano-labels_feedback", fixed = TRUE)
  expect_match(html, "view-volcano-plot", fixed = TRUE)
  expect_false(grepl("view-volcano_y_metric", html, fixed = TRUE))
  expect_false(grepl("view-volcano_labels", html, fixed = TRUE))
})

volcano_test_data <- function() {
  data.frame(
    symbol = c("A", "Dup", "Dup", NA_character_, ""),
    feature_id = paste0("gene_", letters[1:5]),
    logFC = c(-2, -1, 0, 1, 2),
    pval = c(0.001, 0.01, 0.5, 0.02, 1),
    FDR = c(0.005, 0.04, 0.6, 0.08, 1),
    stringsAsFactors = FALSE
  )
}

test_that("fvolcanoPlotServer exposes selected keys and label choices", {
  rdat <- shiny::reactiveVal(volcano_test_data())
  active_value <- shiny::reactiveVal(TRUE)
  selected_event_value <- shiny::reactiveVal(NULL)
  shiny::testServer(
    function(id) {
      fvolcanoPlotServer(
        id,
        data = shiny::reactive(rdat()),
        event_source = "volcano_test",
        hover = c("logFC", "FDR"),
        active = shiny::reactive(active_value()),
        .selected_event = shiny::reactive(selected_event_value())
      )
    },
    {
      expect_equal(
        names(label_choices()),
        c("A", "Dup (gene_b)", "Dup (gene_c)", "gene_d", "gene_e")
      )

      session$flushReact()
      selected_event_value(data.frame(key = c("gene_b", "gene_c")))
      session$flushReact()
      expect_equal(selected(), c("gene_b", "gene_c"))

      rdat(volcano_test_data()[1:2, ])
      session$flushReact()
      expect_equal(unname(label_choices()), c("gene_a", "gene_b"))
      expect_equal(selected(), "gene_b")

      active_value(FALSE)
      session$flushReact()
      expect_equal(selected(), character())
    }
  )
})

test_that("fdgeView uses the local volcano wrapper", {
  code <- readLines(testthat::test_path("../../R/fdge-shiny-modules.R"))
  ui.code <- readLines(testthat::test_path("../../R/fvolcanoPlot-modules.R"))

  expect_true(any(grepl("fvolcanoPlotServer", code, fixed = TRUE)))
  expect_true(any(grepl("fvolcanoPlotUI", code, fixed = TRUE)))
  expect_false(any(grepl("FacileShine::fvolcanoPlot", code, fixed = TRUE)))
  expect_true(any(grepl("FacileShine::multiValueSelectizeOptions", ui.code, fixed = TRUE)))
  expect_false(any(grepl("document.execCommand", ui.code, fixed = TRUE)))
})
