# lifeTimes 0.1.1

Correctness release. The statistical meaning of outputs is part of the API,
so every change that can alter a number is listed first.

## Changes that can alter results

* **Time order.** Each unit's CCF is now computed on its series in time
  order. Before, the shared time axis followed the order in which time values
  first appeared in the input. When units started at different times, or input
  rows were not sorted, series were silently reordered. In the README
  `sampleCells` example, 41% of cell x pair CCFs had a different lag at maximum.
  Time points missing from every unit are now inserted as NA, so one lag is one
  time step. If sampling is irregular, a warning says that lags count rows.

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
  * missing or non-numeric columns
  * unit IDs reused across categories
  * repeated (unit, time) rows
  * "/" in IDs or category values
  * the wrong number of categorical variables for the plotting mode
  * several pairs with two categorical variables (previously pooled)
  * malformed pairs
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
  giving one row per unit.
* `lts_input()` defaults match `lts_in()`.
* Progress output uses `message()`.
* `R CMD check` is clean apart from the installed-size note (README images).
* Tests: 44 tests in place of the single placeholder, covering each fix above.
