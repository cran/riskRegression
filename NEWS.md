# riskRegression 2026.12.19

## New features

* Added `IPWbox()` for supplying treatment and censoring probabilities and their
  influence functions to `ate()`, with `drop1()` methods for modifying weights.
  Treatment and censoring weights can be retained using `store = list(weights =
  TRUE)`, extracted with `weights()`, and inspected through the plotting methods.
* Added `as.data.frame()` methods for `ate`, `predictCox` and `predictCSC` objects,
  and `plot()` methods for treatment-effect and Cox prediction objects.
  Use `plot()` to display these graphs; the corresponding `autoplot()` methods
  return the plot and plotting data without explicitly printing the graph.
* Expanded Cox and cause-specific Cox prediction plots, including at-risk tables
  through `atRisk` and control over axis limits.
* `Score()` gains `model.batch.size` for scoring large model lists in batches
  during external validation. Set a positive integer together with
  `contrasts = FALSE` and omit `keep = "vcov"` to reduce intermediate memory
  use. The default, `Inf`, processes all models together. Batches share the
  censoring model and the null model. Batching is not available with resampling;
  retained predictions, plotting data and influence functions still require
  memory proportional to the complete result.
* `Score()` supports `ibs.method = "trapezoidal"` for integrated Brier scores.
  The default, `"left"`, retains the existing left-endpoint integration rule.
  With `verbose = TRUE`, a warning recommends trapezoidal integration when a
  left-endpoint grid omits observed event or censoring times.
* `Score()` now defaults to `verbose = FALSE`. Set `verbose = TRUE` to enable
  warnings or `verbose = 2` to enable both warnings and messages. Silent mode
  also suppresses the resampling progress bar.

## Bug fixes

* Fixed integer overflow in AUC influence-function calculations for sample sizes
  above 46,340, which could produce incorrect standard errors and confidence
  intervals or missing values with Cox-model censoring weights.
* Fixed cause-specific Cox prediction with factor interactions and strata, and
  preserved all relevant covariates when compressing large prediction datasets.
* Updated event-history variable handling in `synthesize()` for compatibility
  with the model's event-history representation.
* Binary bootstrap AUC estimates no longer depend on whether ROC plotting data
  are requested. ROC breakpoints are sorted independently of AUC integration.
* Repeated cross-validation and leave-one-out bootstrap scoring use the correct
  censoring weights at each prediction horizon. Sparse bootstrap validation
  samples align weights using the original subject identifiers.
* ROC aggregation during resampling preserves the false-positive and
  true-positive rate grid and avoids duplicate time columns.
* Precomputed prediction matrices retain the correct columns when prediction
  horizons are sorted or horizons beyond follow-up are removed.
* `use.event.times = TRUE` removes duplicates from the combined evaluation grid.
* `keep = "vcov"` no longer fails for Brier-only scoring or when inference is
  disabled.
* Missing predictions raise an error at every verbosity level, including silent
  operation.
* Binary outcomes accept an explicit event label through `cause`; the null model
  uses the selected event consistently.
* Bootstrap scoring with socket clusters no longer attempts to export a
  variable that is computed inside each worker.
* Binary cutpoint standard errors use `risk >= cutpoint`, consistently with the
  corresponding point estimates.

## Performance and memory

* Bootstrap cross-validation computes split-level metrics as predictions become
  available. Predictions from all splits are retained only when predicted risks
  or calibration plotting data are requested.
* Bootstrap cross-validation avoids allocating unused censoring-model influence
  functions.
* Binary AUC inference avoids constructing a full covariance matrix when neither
  contrasts nor covariance output are requested.
* Covariance and contrast calculations reuse extracted influence functions and
  estimates. AUC calculations carry fewer intermediate data columns, and
  unchanged prediction matrices are no longer copied unnecessarily.
* Left-endpoint integrated Brier scores use cumulative integration on sorted,
  unique, nonnegative time grids while retaining the existing calculation for
  other grids.

## Documentation

* Corrected spelling and wording throughout function documentation.
* Clarified integrated Brier score conventions and documented memory usage,
  model batching and bootstrap prediction retention in `Score()`.
