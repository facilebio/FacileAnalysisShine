test_that("fdgeViewUI keeps volcano wrapper and delegates plot controls", {
  ui <- fdgeViewUI("view")
  html <- paste(as.character(ui), collapse = "\n")

  expect_match(html, "view-volcanobox", fixed = TRUE)
  expect_match(html, "view-volcanotoggle", fixed = TRUE)
  expect_match(html, "view-volcanoplotdiv", fixed = TRUE)
  expect_match(html, "view-volcano-y_metric", fixed = TRUE)
  expect_match(html, "view-volcano-labels", fixed = TRUE)
  expect_match(html, "view-volcano-plot", fixed = TRUE)
  expect_false(grepl("view-volcano_y_metric", html, fixed = TRUE))
  expect_false(grepl("view-volcano_labels", html, fixed = TRUE))
})

test_that("FacileAnalysisShine depends on reusable volcano provider only", {
  desc <- read.dcf(testthat::test_path("../../DESCRIPTION"))
  imports <- desc[1L, "Imports"]

  expect_match(imports, "FacileShine \\(>= 0.98.42\\)")
  expect_false(grepl("ggrepel", imports, fixed = TRUE))
  expect_false(grepl("htmltools", imports, fixed = TRUE))
})
