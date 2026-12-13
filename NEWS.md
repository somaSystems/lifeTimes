# reverb (development version)

* Renamed from lifeTimes: the package is for any pair of time series, not only
  biological ones. Function names are unchanged. A pkgdown website with
  worked examples is at https://somasystems.github.io/lifeTimes/.
* `ccf_test()`: tests a difference in a feature between two groups, paired
  (`pair_by`) or between independent units (`unit`), with a permutation test
  that can shuffle within blocks (`block`), on Fisher z by default. It warns
  when `peak_r` looks like noise (peaks scattered across lags).
* `remove_shared` in `ccf_profiles()` and `ccf_null()`: removes the component
  shared by units of a stratum (e.g. cells in a well) before correlating, by
  regressing each unit on the leave-one-out stratum mean. Features report
  how big the shared part was (`shared_r0`, `shared_r2_x`, `shared_r2_y`,
  `shared_beta_x`, `shared_beta_y`).

# lifeTimes 0.2.0

A lean rewrite. The 0.1 interface (`lts_in()` and its summary tables) is at
tag `v0.1.1`.

* New interface: `ccf_profiles()`, `ccf_features()`, `ccf_null()`,
  `ccf_compare()`, `ccf_grid()`, `plot_ccf()`, `plot_coupling()`.
* Pairs are formulas, `y ~ x`; a peak at lag k > 0 means x leads y.
* Default estimator is Pearson on complete pairs at each lag;
  `method = "ccf"` reproduces 0.1.x (`stats::ccf()`).
* Units can be identified by several columns; groups must be constant within
  a unit.
* A shuffled-unit null, length-matched and stratified, with `ccf_compare()`
  for observed-versus-null summaries.
* No dependencies beyond base R (`stats`, `utils`); ggplot2 is suggested for
  the two plots.
* `prewhiten = TRUE` (or a fixed AR order) in `ccf_profiles()` and
  `ccf_null()` removes the autocorrelation of x before correlating, so a
  persistent driver does not create correlation at negative lags.
* Bundled data: `rivers` (rainfall and flow, a positive control).
* First CRAN release. Licence corrected to BSD 3-Clause in DESCRIPTION, to
  match the LICENSE file and GitHub; URL and BugReports added.
* Every output is defined in `docs/SPEC.md`; `AGENTS.md` lists the
  invariants, each of which has a test.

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
  * One time step is used for the whole dataset: the new `.timeStep`
    argument, or, if it is NULL, the median of the single-step gaps within
    units.
  * Each unit keeps its own start time, so stage positions acquired seconds
    apart do not interfere.
  * Each gap is assigned round(gap / step) steps and missing time points are
    filled with NA, so one lag is one time step.
  * Gaps further than 0.25 from a whole number of steps make the unit
    "irregular": lags then count observations, with a warning.
  * Frames placed by rounding across a gap of two or more steps give a
    warning.
  * Units typically observed only every 2+ steps give a warning.
  * Units whose single-step gaps are consistently more than 5% off the step
    give a warning: a different sampling interval, not jitter.
  * An implausibly small inferred step (near-duplicate time points) stops,
    with advice to set `.timeStep`.
  * The new exported `lts_time_grid()` shows how every unit was placed: steps,
    status, inserted points and largest deviation.

* **Default `lag.max` is shared.** With `.lagMax = NULL`, all units use one
  `lag.max`: the `stats::ccf()` default for the *median* number of observations
  per unit. This is the same value as 0.1.0 for the bundled datasets (±16 and
  ±13). Adding one unusual unit no longer moves every unit's lag range. For
  features compared across datasets, set `.lagMax` explicitly. If unit
  lengths differ by more than 4x, a warning says that the default may cut off
  longer units' peaks. Units are padded with NA so every unit has the same set
  of lags. Lags with fewer than 5 paired observations give no CCF value.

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
  This rule favours the higher mean, so the mean CCF at the mode is biased
  upward in tied groups. With few units per group the mode is a weak
  statistic; check the tie counts.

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

## Known limitation (unchanged from 0.1.0)

* CCFs are `stats::ccf(na.action = na.pass)`, which divides each lag's sum by
  (pairs + lag) but normalises by each series' variance over all its points.
  This is not a Pearson correlation on complete pairs. With heavy missingness
  it is attenuated and its peak can move. For example, a unit with 40% of
  frames lost gives about 0.75 rather than 1 for identical shifted series.
  Changing the estimator is a scientific decision and is left for a later
  version.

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
* Tests: 71 tests in place of the single placeholder, covering each fix above.
  Most fail on 0.1.0. The rest guard behaviour that was already correct.
