# Speedup Ideas

Small performance ideas for later passes. Each should preserve current behavior
unless noted.

## 1. Cache Model Sample Annotation Joins

**Where:** `R/flm_def-shiny-modules.R`, `flmDefRunServer()`.

Build a `model_samples <- reactive({...})` from active samples and active sample
annotation, then let the model reactive consume `model_samples()` instead of
repeating the annotation join on every model-input edit.

**Impact:** Medium on larger sample sets. Confirm whether `active_pdata()` should
remain isolated or become an explicit dependency.

## 2. Cache PCA Feature-Color Augmentation

**Where:** `R/fpca-shiny-modules.R`, `fpcaViewServer()` / `pcaviz`.

Cache `with_assay_data()` results for PCA feature-color selections by assay,
feature, batch, and PCA result context. Reuse cached values when users click
through the same loading features.

**Impact:** Medium to high in interactive PCA sessions. Cache keys must include
enough context to avoid stale feature values.

## 3. Cache Run-Option Feature Tables

**Where:** `R/fdge-shiny-runOptions.R`, `R/fpca-shiny-runOptions.R`.

Cache `assay$features()` once per assay change, then derive feature classes and
selected feature universes from that table.

**Impact:** Low to medium, higher for assays with large feature annotation
tables. Verify whether downstream code needs a table or only feature IDs.

## 4. Avoid Repeated `fdge_methods()` Filtering

**Where:** `R/fdge-shiny-runOptions.R`, `can_sample_weight`.

If `fdge_methods()` is static during a session, compute it once in
`fdgeRunOptions()` and reuse the table inside `can_sample_weight`.

**Impact:** Low. Keep the assay-specific `fdge_methods(assay_type., on_missing =
"warning")` call if its warning behavior is intentional.

## 5. Split Volcano Label Proxy Updates

**Where:** `R/fdge-shiny-modules.R`, volcano proxy observer.

Label changes currently share the cutoff/y-axis observer and resend full point
vectors. A label-only observer could relayout only `annotations`.

**Impact:** Medium for large volcano plots when editing labels. Requires keeping
the main point trace stable.

## 6. Precompute Volcano Y-Axis Values

**Where:** `R/fdge-shiny-modules.R`, `volcano_data()`.

Add `yaxis_pval = -log10(pval)` and `yaxis_fdr = -log10(FDR)` once in
`volcano_data()`, then select the requested column during proxy updates.

**Impact:** Low to medium on large DGE tables. Preserve current handling of
zero, missing, and non-finite values.

## 7. Revisit FFSEA Run-Option UI Resetting

**Where:** `R/ffsea-shiny-runOptions.R`, `ffseaRunOpts()`.

`if (TRUE || state$aclass != aclass)` forces a UI rebuild on every result change.
Removing `TRUE ||` would preserve options for same-class result updates.

**Impact:** Low to medium. This changes UX reset semantics, so it needs an
explicit product decision.
