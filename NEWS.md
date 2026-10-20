# lifeTimes 0.1.1

Correctness release. The statistical meaning of outputs is part of the API,
so every change that can alter a number is listed first.

## Changes that can alter results

* **Time order, per unit.** Each unit's CCF is now computed from that unit's
  own rows, sorted by its own time values. Before, all units shared one wide
  table whose rows followed the order in which time values first appeared in
  the input. When units started at different times, or input rows were not
  sorted, series were silently reordered. In the README `sampleCells` example,
  41% of cell x pair CCFs had a different lag at maximum.
  * Each unit gets its own time grid. Its step is the median gap between its
    time points.
  * Gaps that are whole numbers of steps are filled with NA, so one lag is one
    time step. The tolerance scales with the size of the time values.
  * Gaps within 10% of a whole number of steps (acquisition jitter) are treated
    the same way, with a message.
  * Otherwise a warning says that lags count observations.
  * Units are never aligned on each other's time points, so stage positions
    acquired seconds apart do not interfere.
  * A warning is given if units are sampled at different steps.

* **Default `lag.max` is shared.** With `.lagMax = NULL`, all units use one
  `lag.max`: the `stats::ccf()` default for the longest unit. This is the same
  value as 0.1.0 for the bundled datasets. Shorter units are padded with NA so
  every unit has the same set of lags.

* **No pooling across variable pairs.** Unit-level summaries
  (`lts_singleton_summ_metadata`, lag-range and `posNegDiff*` summaries,
  lag at max, mode lag) are computed per unit *and* pair. Before, several pairs
  per unit (one categorical variable, `.plot_measured_variables = TRUE`) were
  pooled into one value, then repeated on each pair's row.

* **"Mean corr at mode lag" means what it says.** `catGroups_mean_corr_atModeLAG`
  and `mean_corr_at_allDataModeLag` are now the mean CCF *at* the mode lag.
  Before, they were the mean of each unit's own maximum, each at its own lag.
  The old quantity is kept as `catGroups_mean_maxCCF` / `mean_maxCCF`. This
  statistic sets facet colour and default facet order in `lts_plot_ccfs()`.

* **Mode-lag ties are broken from the data.** When several lags are equally
  frequent as per-unit peaks, the one with the highest mean CCF across the
  group's units is chosen. Remaining ties go to the smallest |lag|. Before, the
  first unit in ID order won, so relabelling IDs could change the mode, the
  mean CCF at the mode and the clustering. `catGroups_ModeLAG_ties` and
  `allDataModeLag_ties` give the number of lags tied at the mode.

* **Per-lag summaries are per pair.** `lts_summ_perLAG` was grouped by lag only,
  so in measured mode it pooled pairs.

* **Raw-series summaries ignore NA.** In `lts_summs_clean()`, mean, median, sd,
  var, IQR, min, max and sum of the input series use `na.rm = TRUE`. Before,
  they returned NA if any value was missing.

* **Lag sign follows pair names.** Pairs named `list(y = , x = )` are matched
  by name, in either order. The CCF is `ccf(y, x)`: lag k estimates
  cor(y[t+k], x[t]), so a positive peak lag means x leads y. Unnamed pairs are
  read as (y, x), as before. Only pairs written `list(x = ..., y = ...)` change
  sign. `lts_pairsMaker()` now returns pairs named `y`, `x` in the same order as
  before.

* **Portions count units.** `n_cat1`, `n_cat2_per_cat1` and `cat2_portion` in
  `lts_catGroups_portions` count distinct units, not CCF rows.

## New outputs

* `lts_singleton_mut_modeMaxCorrLAG` gains `LAGatMaxAbsCCF` and `CCFatMaxAbs`:
  the lag of the largest |CCF| and the signed CCF there. `maxCCF` and
  `LAGatMaxCCF` still use the signed maximum, which ignores strong negative
  coupling.

## Errors instead of wrong or cryptic results

* `lts_input()` validates input before computing anything. It rejects:
  * missing columns, non-numeric measured variables, and NA or non-finite
    times
  * unit IDs reused across categories
  * repeated (unit, time) rows
  * `.metaData` that varies within a unit (it duplicated CCF rows)
  * the wrong number of categorical variables for the plotting mode
  * several pairs with two categorical variables (previously pooled)
  * malformed pairs, including a bare pair not wrapped in a list
* Time columns may be numeric, Date, POSIXct or difftime. Measured variables
  may be logical.
* Categorical variables that are not fully crossed stop with a clear message
  instead of failing in `hclust()`.
* Series are selected by exact column name. Variable names that are prefixes
  of one another (`area`, `area_nuc`) and IDs containing regex characters
  (`1.5`, `125`) no longer fail.
* Removing NA CCFs (e.g. a constant series) no longer fails when dplyr is not
  attached.

## Plotting

* `lts_plot_ccfs()` honours `plotType` and returns the plot. The compound
  plot is drawn and returned invisibly as a gtable. The unimplemented
  `"rawTraces"` and `"clusteredLines"` choices are removed. With one level of
  category 1 it returns the faceted plot.
* `lts_plot_ClustSum()` with `.removeInstanceOfCategoricalByName` removes the
  matching levels of the named column and returns the heatmap (it used to
  return a data frame).
* `lts_plot_coupled()` labels its axes, including the lag-sign meaning of x.

## Other

* `lts_summs_clean()` works with one categorical variable and several pairs.
  With several pairs it widens by pair (`Y_vs_X_zeroLAG_mean_corr`, ...),
  giving one row per unit. With one pair the columns are those of 0.1.0,
  except three that held constant labels (`negativeLAG_lag_range`,
  `positiveLAG_lag_range`, `zeroLAG_lag_range`).
* `lts_tsToWide()` is no longer used by `lts_in()`. It remains as an
  inspection helper, sorted by time.
* `lts_pairsMaker(defined = TRUE)` accepts factor columns. If the columns are
  named `y` and `x` it uses those names; otherwise the first column is y.
* `lts_input()` defaults match `lts_in()`.
* Progress output uses `message()`.
* `R CMD check` is clean apart from the installed-size note (README images).
* Tests: 61 tests (133 expectations) in place of the single placeholder,
  covering each fix above. 50 of them fail on 0.1.0. The other 11 guard
  behaviour that was already correct.
