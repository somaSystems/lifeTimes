# lifeTimes 0.2 specification

This document defines every output of the package. If the code and this
document disagree, the code is wrong. Changing a definition here is an API
change and needs a `NEWS.md` and `docs/DEVLOG.md` entry.

## 0. Purpose and evidence

**Biological question.** For paired time series measured in the same unit
(e.g. ERK activity and cell area in one tracked cell), does one variable lead
the other, by how much, and is that relationship stronger within a unit than
between units with the same history?

**What the package does.** For every unit and every pair of variables it puts
the unit on an explicit time grid, computes the cross-correlation function
(CCF), reduces it to a few features with fixed definitions, and compares them
with a null in which units are shuffled within strata.

**What it does not do.** It does not fit models, cluster, or classify. It is
not a claim that CCF features carry biological signal: that is an empirical
question (see the falsification experiment in the October 2026 audit), and the
null (§6, §7) exists so that users can test it on their own data.

**Evidence that the definitions behave as stated** is in `tests/testthat`:
every numbered invariant in `AGENTS.md` has a test whose expected value is
computed independently of the code under test. The river data (§8) is a
positive control with known physics.

## 1. Inputs

`ccf_profiles(data, pairs, unit, time, groups = NULL, lag_max = NULL,
method = "pearson", transform = "none", time_step = NULL, min_obs = 10,
prewhiten = FALSE)`

- `data`: a data frame in long form, one row per unit per time point.
- `pairs`: a formula `y ~ x`, a character string `"y ~ x"`, or a list of
  these. Each side is exactly one column name. Both columns must be numeric
  or logical. A pair with the same variable on both sides, a duplicated pair,
  and a formula with more than one term on either side are errors.
- `unit`: one or more column names. A unit is the combination of their
  values. Missing values in unit columns are an error.
- `time`: one column: numeric, integer, Date, POSIXct or difftime, with no
  missing or non-finite values.
- `groups`: columns describing the unit (treatment, replicate, season...).
  They must be constant within a unit; otherwise it is an error naming the
  first offending unit and column.
- A (unit, time) combination that occurs more than once is an error.
- Missing values in the measured variables are allowed.

## 2. Time grid

1. **One time step per dataset.** `time_step` if given, in the units of
   `as.numeric(time)` (days for Date, seconds for POSIXct). Otherwise it is
   inferred from within-unit gaps: the median of the gaps shorter than 1.5
   times their 10th percentile. An inferred step smaller than 1% of the median
   gap is an error (near-duplicate time points).
2. **Each unit on its own grid.** A unit's grid starts at its own first time
   point. Units are never aligned on each other's time points.
3. Each gap is assigned `k = round(gap / step)` steps; the `k - 1` missing
   points are inserted as NA, so one lag is always one time step.
4. **Status** per unit: `exact` (every gap within floating-point tolerance of
   a whole number of steps), `approx` (every gap within 0.25 of one),
   `irregular` (otherwise, or the grid would exceed 1e5 points), `single`
   (one time point).
5. **Warnings** (never silent): an `approx` unit with a gap of 2+ steps (frames
   placed by rounding); an `irregular` unit (lags count observations in time
   order, not time steps); a unit whose typical single-step gap is more than
   5% off the step; a unit typically observed only every 2+ steps. A message
   reports the inferred step and the number of inserted points.
6. `ccf_grid(data, unit, time, time_step = NULL)` returns one row per unit:
   unit columns, `n_obs`, `n_grid`, `step`, `status`, `inserted`, `max_dev`,
   `max_gap_steps`, `typical_gap_steps`.

## 3. Transform (per unit, per variable, on the grid)

- `"none"`: the series as given.
- `"detrend"`: residuals of a least-squares line on grid position, fitted to
  the non-missing points. Fewer than 3 non-missing points gives all NA.
- `"diff"`: first difference on the grid, `v[t] - v[t - 1]`; NA where either
  is NA. The grid loses its first point.

**Trend warning.** With `transform = "none"`, if more than 25% of (unit,
variable) series have |cor(value, grid position)| > 0.5, a warning suggests
`transform = "detrend"`: shared trends inflate CCFs at every lag.

## 3a. Removing the shared component (`remove_shared`)

`remove_shared` names column(s) that define strata of units sharing an
environment (a well, an imaging session, a season and region). It is applied
after the transform and before prewhitening.

- Units are placed on one time axis: unit u starts at grid row
  `round((t0_u - min t0) / step)`.
- For each stratum, variable v and time t, the leave-one-out mean
  m_{-u}(t) is the mean of v over the *other* units of the stratum observed at
  t (NA if none).
- Each unit's series is regressed on m_{-u}, with an intercept, over the time
  points where both are present (at least 5, else all NA). The residual
  replaces the series. The slope is `shared_beta` (the unit's response size)
  and the R^2 is `shared_r2` (the share of the unit's variance that is shared).
- Units in strata of fewer than 3 units get NA series, with a warning.
- Profiles are also computed without removal; per (unit, pair) `raw_r0` and
  `raw_peak_r` are kept, and features report `shared_r0 = raw_r0 - r0`.
- `ccf_null()` with `remove_shared` residualises first, then permutes: null
  pairs are residual y of unit i with residual x of unit j, aligned on real
  time. `ccf_compare()` refuses features and null with different
  `remove_shared`.

Leave-one-out keeps a unit's own signal out of the mean it is regressed on;
with n units per stratum, the plain mean would contain 1/n of the unit itself.

## 4. Estimators

For the pair `y ~ x` and lag k (in steps):

**r(k) = cor(y(t + k), x(t)). A peak at k > 0 means x leads y.**

- `method = "pearson"` (default): the Pearson correlation of the complete
  pairs `(y[t + k], x[t])`, i.e. `stats::cor()` on them. NA if fewer than
  `min_obs` complete pairs or if either side has zero variance. Missing frames reduce
  `n` but do not bias r towards 0.
- `method = "ccf"`: exactly `stats::ccf(y, x, lag.max, na.action = na.pass,
  plot = FALSE)`, the 0.1.x estimator. It uses each series' overall mean and
  variance and divides by the full length, so it shrinks towards 0 at large
  lags, and with missing values it mixes different subsets of time points.
- `n` is the number of complete pairs at each lag, reported for both methods.

**Swap symmetry.** r for `x ~ y` at lag k equals r for `y ~ x` at lag −k,
exactly, for both methods, without pre-whitening (the filter comes from x, so
swapping the pair changes it).

**Pre-whitening** (`prewhiten`, applied after `transform`, per (unit, pair)).
`FALSE`: none. Otherwise an AR(p) model is fitted to x by Yule-Walker
(`stats::ar.yw`, missing values passed, mean removed), with p chosen by AIC up
to `min(10, n_x %/% 10)` (`TRUE`) or fixed (a whole number). The filter
`z(t) - sum_i phi_i z(t - i)` is applied to centred x and to centred y; the
first p points and the p points after a missing value become NA. A constant x
or fewer than 10 present values: no filter. The x residuals are close to white
noise, so r(k) then estimates the response of y to an unexpected pulse of x,
without the echo a persistent x gives at negative and neighbouring lags. The
setting is an attribute and `ccf_compare()` refuses a mismatch.

**lag_max.** One value for the whole dataset, so that profiles are comparable.
Default: `min(floor(10 * log10(n_med / 2)), floor(n_med / 4))` with `n_med`
the median grid length: the `stats::ccf` default for the median unit, capped
at a quarter of its length, at least 1. If grid lengths
differ by more than 4x, a warning says that long units' peaks may lie beyond
`lag_max`. If `lag_max > n_grid - min_obs` for some units, a warning says how
many units will have NA at the outer lags.

**min_obs.** A (unit, pair) with fewer than `min_obs` time points where both
variables are present is dropped, with a warning giving the count. Default 10.
It is also the minimum number of complete pairs for a lag to have a Pearson
r, and for a lag to be eligible as the peak (both methods): otherwise peaks
drift to outer lags, where few pairs make |r| large by chance.

## 5. Profiles

`ccf_profiles()` returns a data frame of class `ccf_profiles`, one row per
(unit, pair, lag), with columns: the unit columns, the group columns, `pair`
(`"y ~ x"`), `y`, `x`, `lag`, `lag_time` (= lag × step), `r`, `n`. Attributes:
`unit`, `groups`, `step`, `lag_max`, `method`, `transform`, `min_obs`, `prewhiten`.

Row order of the input does not change the output. Output rows are sorted by
unit (in order of first appearance after sorting the unit columns), pair (in
the order given), lag.

## 6. Features

`ccf_features(profiles)` returns one row per (unit, pair), keeping the unit
columns, group columns, `pair`, `y`, `x`:

| Feature | Definition |
|---|---|
| `r0` | r at lag 0 |
| `peak_lag` | lag of the largest \|r\| among lags with non-missing r and `n >= min_obs` |
| `peak_r` | r at `peak_lag`, sign kept |
| `peak_time` | `peak_lag` × step |
| `peak_n` | complete pairs at `peak_lag` |
| `pos_mean` | mean of non-missing r at lags 1..L |
| `neg_mean` | mean of non-missing r at lags −L..−1 |
| `asym` | `pos_mean − neg_mean` (> 0: x leads y) |
| `central_mean` | mean of non-missing r at \|k\| ≤ max(1, floor(L / 4 + 0.5)) |
| `n0` | complete pairs at lag 0 |
| `at_boundary` | `abs(peak_lag)` equals the largest \|k\| that could be the peak (non-missing r, `n >= min_obs`): L, or less when outer lags have too few pairs. The true peak may lie beyond it |

L is `lag_max`. **Peak ties** (equal \|r\|) are broken by the smaller \|k\|,
then by the more negative k. A profile with no non-missing r has NA features
and `at_boundary = NA`.

## 7. Null and comparison

`ccf_null(data, pairs, unit, time, groups = NULL, strata = groups, n_rep = 100,
seed = NULL, ...)` takes the same arguments as `ccf_profiles()` (`...` passes
`lag_max`, `method`, `transform`, `time_step`, `min_obs`, `prewhiten`) and returns the
features of permuted pairs with extra columns `rep`, `donor`, `self` and
`n_overlap`.

- **Permutation within strata.** In each replicate, the x series are
  permuted among the units of each stratum (the combination of `strata`
  columns) by a uniformly random permutation; each unit's y is paired with
  the x it received. The identity is one of the permutations, so a unit can
  keep its own x (`self = TRUE`). This makes the observed pairing exchangeable
  with the replicates: for units that are exchangeable within strata,
  `ccf_compare()` is an exact test. (A null that forbids self-pairing, or
  draws donors independently per unit, is not: its replicates vary less than
  the observed statistic, and with strata of 2 it has no variance at all.)
- **Aligned on real time.** Each unit's grid starts at its own first time
  point, placed on a shared time axis (`round((t0 - min(t0)) / step)`). y of
  unit i at time t is paired with x of the donor at the same time t, using
  only the time range the two share (`n_overlap`). A shared stimulus or drift
  is therefore kept in the null. Transforms are applied to the overlap.
- **Eligible units are fixed before any draw**, per (stratum, pair): units
  kept for that pair by `min_obs`, regularly sampled, and sharing at least
  `min_obs` time points with every other eligible unit of the stratum
  (units are removed greedily, the one with the most short overlaps first).
  Excluded (unit, pair) give a warning. The x series of a pair are permuted
  among its eligible units only, so the set of units in the null does not
  depend on the draws, `n_rep` or `seed`.
- A permuted pairing that still has fewer than `min_obs` complete points
  (because of missing values) is kept as a row with NA features, with a
  warning giving the count.
- **Irregular units** (no grid, see §2) cannot be aligned on real time and
  are left out of the null, with a warning. A unit whose start is more than
  a quarter step off the shared time grid is rounded, with a warning.
- **Exactness needs a common time range.** Observed pairs use a unit's whole
  series; permuted pairs use the overlap. When units cover different time
  ranges and a shared signal changes over time, the two are not exchangeable
  and p-values can be too small (40% rejection at alpha 0.05 in a simulation
  with a shared AR(0.9) driver and starts offset by up to half the track).
  A warning is given when more than 5% of permuted (non-self) pairs share
  less than 95% of the recipient's time points; the remedy is to crop to a
  common window or align time. The test is exact when units are exchangeable
  within strata, cover a common time range, and every permuted pairing is
  usable.
- A unit alone in its stratum has no null (warning). Missing values in a
  strata column are an error. Strata of 2 to 4 units
  give a warning: their null has few distinct permutations, so p-values
  cannot be small.
- `lag_max` is fixed from the observed data, so null and observed profiles
  share lags. Grid, trend and `min_obs` warnings are shown, as for
  `ccf_profiles()`.
- **Seed.** `seed` makes results reproducible and restores the caller's RNG
  state afterwards.

`ccf_compare(features, null, feature = "peak_r", by = NULL, stat = mean,
alternative = "two.sided")` summarises observed and null features per (`by`
columns, pair): `observed` = stat over units, the null distribution of the
same stat per replicate, `null_mean`, `null_sd`, `z`, and
`p = (1 + #{null at least as extreme}) / (1 + n_rep)`. "Two-sided" measures
extremeness as the distance from the mean of all `n_rep + 1` values (the
replicates and the observed), so that the observed is treated like a
replicate; `null_mean` reports the replicates' mean. `z` is NA when the null
SD is 0. Every (`by`, pair) in `features` gets a row; one with no units in
the null has `n_units = 0` and NA results. Only units present in the observed features and in every null replicate
are used (a warning gives the number left out), so all summaries are over
the same units. A mismatch in `lag_max`, `method`, `transform`, `min_obs` or
the time step between `features` and `null` is an error.

## 7a. Testing a difference (`ccf_test()`)

- Values are transformed by `atanh` (clamped to |r| < 1) unless
  `transform = "none"`; group means are reported back by `tanh`.
- Paired (`pair_by`): values are averaged within (pair, level); incomplete
  pairs are dropped; d = level1 - level2 per pair. `p_t` is a one-sample
  t-test of d; `p_perm` uses `n_perm` random sign flips of d,
  p = (1 + #|mean flipped| >= |mean d|) / (1 + n_perm).
- Between groups: values are averaged within (unit, level) (`unit`, default:
  each row); a unit in both levels is an error. `p_t` is Welch's t-test;
  `p_perm` shuffles labels among units, within each `block` if given.
- `estimate`, `conf_low`, `conf_high` are on the analysis scale.

## 8. Data

`rivers`: daily rainfall (`rainfall`, mm... as recorded) and flow (`flow`,
m³/s) for two English catchments, the Ash at Mardock and the Thames at
Kingston, 1983 onwards, split into catchment-season-year units (`key`), with
`day` = day within the season and `year` = the year in which the season
starts (winter spans two calendar years). Rain leads flow, by about one day
in the small Ash catchment and two in the Thames: this is a test.

## 9. Plots (ggplot2 in Suggests)

- `plot_ccf(profiles, facet = NULL, colour = NULL, pair = NULL)`: one thin
  line per unit, and the mean r per lag (per colour group) as a thick line;
  a vertical line at lag 0. Facets and colours are column names. Returns a
  ggplot object.
- `plot_coupling(features, colour = NULL, facet = NULL)`: `asym` (x) against
  `peak_r` (y), one point per (unit, pair), with reference lines at 0.
  Returns a ggplot object.
- Without ggplot2, both stop with an installation message.
