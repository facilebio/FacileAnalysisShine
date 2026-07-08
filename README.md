<!-- README.md is generated from README.Rmd. Please edit that file -->

# FacileAnalysisShine

The `FacileAnalysisShine` package provides Shiny modules and gadgets for
creating and exploring `FacileAnalysis` results.

## Package Boundaries

The Facile packages separate data access, analysis logic, and Shiny interfaces:

- `FacileData` defines the data-access API and `FacileDataStore` objects.
- `FacileAnalysis` defines analysis methods, result objects, and reusable
  non-Shiny visualization/reporting helpers.
- `FacileShine` defines Shiny primitives for interacting with `FacileData`
  objects.
- `FacileAnalysisShine` composes those pieces into analysis-specific Shiny
  modules and gadgets.

## Analysis Modules

This package includes Shiny modules for common `FacileAnalysis` workflows:

- `flmDefRunServer()` / `flmDefRunUI()` for model definition.
- `fdgeRunServer()` / `fdgeRunUI()` for differential-expression execution.
- `fdgeViewServer()` / `fdgeViewUI()` for differential-expression result
  exploration.
- `fpca*` modules for PCA workflows.
- `ffsea*` modules for feature-set enrichment workflows.

## Volcano Plots

Volcano plot rendering lives in `FacileAnalysis::fvolcanoPlot()` so analysts can
reuse it without Shiny. This package provides the Shiny wrapper module
`fvolcanoPlotServer()` / `fvolcanoPlotUI()` and uses it from `fdgeView`.
