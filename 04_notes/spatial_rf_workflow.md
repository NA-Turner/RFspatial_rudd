# Spatial Random Forest Workflow

Run `02_scripts/01_functions/Random Forest Spatial CV.R` from the project root.
It is a standalone alternative to the original script; it does not source or
modify that script. It does not write output files or overwrite existing models.
Run it in a fresh R session when practical.

## Settings

- `block_size_m = 1000`: a provisional spatial scale, not an estimated optimum.
  Justify it using ecology, sampling geometry, and autocorrelation diagnostics.
- `folds = 5`: five outer validation folds; each outer training set uses the
  other four fold groups for inner tuning and threshold selection.
- `search_iterations = 50`: random hyperparameter combinations per search.
- `num_trees = 1000`: fixed for all comparisons, including final fitting.
- `permutation_repeats = 10`: shuffles per predictor per outer validation fold.
- `winter_sav_zero = FALSE`: optionally apply the winter SAV scenario to both
  observations and the mapping grid. Run scenarios separately and retain results
  under different names. Do not select scenarios using outer-fold performance
  and then present that performance as independent validation.
- `make_pdp = TRUE`: six one-way PDPs using the final model.
- `make_maps = FALSE`: mapping requires the grid workbook in `grid_path` with
  depth_m, SAV (or sav), zone, fetch, shoreline_distance_m, longitude, latitude.
  The original workbook path must be checked before enabling this option.

The default analysis fits roughly 1,276 forests: five outer iterations with
50-by-four inner tuning fits, four threshold fits and one validation fit each,
then 50-by-five final tuning fits and one final fit. PDPs and permutation
importance add prediction work. For a preliminary execution check, lower the
search iterations and tree count, then restore them for the actual analysis.

## Method

Spatial block assignments are created once and preserved exactly in mlr.
The existing random 70/30 split is not used. Each observation receives one
outer held-out prediction, from a model whose hyperparameters and classification
threshold were selected without that observation's outer fold.

Inner thresholds maximize pooled inner-validation sensitivity + specificity - 1.
Classification uses probability >= threshold. These thresholds are selected
within training data; outer-fold TSS estimates the performance of this selection
procedure. No outer-fold threshold is chosen after seeing outer outcomes.

Permutation importance is evaluated on each outer holdout using its corresponding
model, not on the final model's training data. Correlated predictors can share or
obscure importance. Fold standard deviations describe variation, not confidence
intervals; fold estimates are dependent because training sets overlap.

Residual diagnostics use outer held-out observed-minus-predicted values. Exact
duplicate coordinates are averaged before the exploratory Moran test, which uses
neighbours within the configured block distance. This does not resolve temporal
dependence or establish a formal test accounting for model selection. Very large
datasets may require spatial aggregation before neighbourhood construction.

Final tuning uses all five spatial groups and the final forest uses all data.
Use the nested outer metrics for performance reporting, not final tuning AUC.
The final model is for interpretation and mapping; its training predictions are
not an independent validation set.

## Results

Results are retained in `spatial_rf_results`:

- `$fold_metrics`, `$metric_summary`, `$confusion_matrix`: nested validation.
- `$oof_predictions`: aligned row IDs, held-out scores, thresholds and residuals.
- `$fold_assignments`, `$spatial_blocks`: auditable spatial grouping.
- `$importance_summary`, `$calibration_data`, `$zone_residuals`, `$moran_result`.
- `$final_model`: mlr model; `$final_rf`: underlying ranger model.
- `$plots$importance`, `$plots$calibration`, `$plots$residuals`.
- `$plots$pdp$depth_m` (or another predictor name): an individual PDP.
- `$surface`, `$plots$suitability`: populated only when mapping is enabled.

Evaluating a plot object in the console shows it. The script ends by returning
the metric summary; plots are retained rather than automatically opening all.

## Interpretation Limits

Blocking does not explicitly model or eliminate spatial autocorrelation. Adjacent
blocks do not guarantee a minimum training-validation distance. Re-run the entire
workflow at defensible alternative spatial scales or seeds as a sensitivity
analysis, not a search for the highest evaluation AUC.

Folds use rand_long/rand_lat, matching the original script. If those coordinates
are randomized around repeated receivers, first verify that all observations
belonging to a receiver or sampling unit remain together. Receiver-level grouping
requires a stable sampling-unit ID, not just jittered coordinates. This workflow
does not generate new absences or validate how the existing absences were sampled.
Future-year prediction requires an additional temporally held-out evaluation.

Scores reflect the supplied presence/absence sampling design. With pseudo-absences
they should not automatically be interpreted as calibrated occurrence probabilities
or occupancy estimates. Calibration compares scores to this sampled response.
Maps are labelled relative suitability and mask numeric extrapolation beyond
individual predictor ranges; this is not a full multivariate novelty assessment.
PDPs can also evaluate poorly supported combinations of correlated predictors.
No habitat-area cutoff or GeoTIFF export is imposed automatically.