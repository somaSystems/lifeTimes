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
method = "pearson", transform = "none", time_step = NULL, min_obs = 10)`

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

## 4. Estimators

For the pair `y ~ x` and lag k (in steps):

**r(k) = cor(y(t + k), x(t)). A peak at k > 0 means x leads y.**

- `method = "pearson"` (default): the Pearson correlation of the complete
  pairs `(y[t + k], x[t])`, i.e. `stats::cor()` on them. NA if fewer than 5
  complete pairs or if either side has zero variance. Missing frames reduce
  `n` but do not bias r towards 0.
- `method = "ccf"`: exactly `stats::ccf(y, x, lag.max, na.action = na.pass,
  plot = FALSE)`, the 0.1.x estimator. It uses each series' overall mean and
  variance and divides by the full length, so it shrinks towards 0 at large
  lags, and with missing values it mixes different subsets of time points.
- `n` is the number of complete pairs at each lag, reported for both methods.

**Swap symmetry.** r for `x ~ y` at lag k equals r for `y ~ x` at lag −k,
exactly, for both methods.

**lag_max.** One value for the whole dataset, so that profiles are comparable.
Default: `floor(10 * log10(n_med / 2))` with `n_med` the median grid length
(the `stats::ccf` default for the median unit), at least 1. If grid lengths
differ by more than 4x, a warning says that long units' peaks may lie beyond
`lag_max`. If `lag_max` is at least `n_grid - 5` for some units, a warning says
how many units will have NA at the outer lags.

**min_obs.** A (unit, pair) with fewer than `min_obs` time points where both
variables are present is dropped, with a warning giving the count. Default 10.

## 5. Profiles

`ccf_profiles()` returns a data frame of class `ccf_profiles`, one row per
(unit, pair, lag), with columns: the unit columns, the group columns, `pair`
(`"y ~ x"`), `y`, `x`, `lag`, `lag_time` (= lag × step), `r`, `n`. Attributes:
`unit`, `groups`, `step`, `lag_max`, `method`, `transform`, `min_obs`.

Row order of the input does not change the output. Output rows are sorted by
unit (in order of first appearance after sorting the unit columns), pair (in
the order given), lag.

## 6. Features

`ccf_features(profiles)` returns one row per (unit, pair), keeping the unit
columns, group columns, `pair`, `y`, `x`:

| Feature | Definition |
|---|---|
| `r0` | r at lag 0 |
| `peak_lag` | lag of the largest \|r\| among non-missing r |
| `peak_r` | r at `peak_lag`, sign kept |
| `peak_time` | `peak_lag` × step |
| `pos_mean` | mean of non-missing r at lags 1..L |
| `neg_mean` | mean of non-missing r at lags −L..−1 |
| `asym` | `pos_mean − neg_mean` (> 0: x leads y) |
| `central_mean` | mean of non-missing r at \|k\| ≤ max(1, round(L / 4)) |
| `n0` | complete pairs at lag 0 |
| `at_boundary` | `abs(peak_lag) == L`: the true peak may lie beyond `lag_max` |

L is `lag_max`. **Peak ties** (equal \|r\|) are broken by the smaller \|k\|,
then by the more negative k. A profile with no non-missing r has NA features
and `at_boundary = NA`.

## 7. Null and comparison

`ccf_null(data, pairs, unit, time, groups = NULL, strata = groups, n_rep = 100,
seed = NULL, ...)` takes the same arguments as `ccf_profiles()` (`...` passes
`lag_max`, `method`, `transform`, `time_step`, `min_obs`) and returns the
features of shuffled pairs with extra columns `rep` and `donor`.

- In each replicate, each unit's y is paired with the x of a **donor**: a
  different unit drawn at random from the same stratum (the combination of
  `strata` columns). **No unit is paired with itself.**
- **Length matching.** Donors are drawn from units in the stratum whose grid
  is at least as long as the recipient's, and the donor's x is taken from its
  first `n` grid points, where `n` is the recipient's grid length. Null pairs
  therefore have the same number of time points as the observed pair. If no
  such donor exists, the longest other unit is used, both series are cut to
  the shorter length, the row has `length_matched = FALSE`, and a warning
  gives the count.
- A unit that is alone in its stratum has no null and is dropped with a
  warning.
- `lag_max` is fixed from the observed data, so null and observed profiles
  share lags.
- **Seed.** `seed` makes results reproducible and restores the caller's RNG
  state afterwards.

`ccf_compare(features, null, feature = "peak_r", by = NULL, stat = mean,
alternative = "two.sided")` summarises observed and null features per (`by`
columns, pair): `observed` = stat over units, the null distribution of the
same stat per replicate, `null_mean`, `null_sd`, `z`, and
`p = (1 + #{null at least as extreme}) / (1 + n_rep)`. "Two-sided" measures
extremeness as the distance from the null mean. Only units present in both
the observed and the null features are used, so both sides average over the
same units.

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
