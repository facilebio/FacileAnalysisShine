library("testthat")
library("checkmate")
library("dplyr")
library("FacileData")
library("FacileAnalysis")
library("FacileAnalysisShine")

FDS <- FacileData::exampleFacileDataSet()

test_check("FacileAnalysisShine")
