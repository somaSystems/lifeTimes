# Cross-correlation profiles per unit and pair

For every unit and every pair \`y ~ x\`, places the unit on a time grid
(see \[ccf_grid()\]) and computes r(k) = cor(y(t + k), x(t)) for k =
-\`lag_max\`..\`lag_max\`. \*\*A peak at k \> 0 means x leads y.\*\*
Definitions are in \`docs/SPEC.md\`.

## Usage

``` r
ccf_profiles(
  data,
  pairs,
  unit,
  time,
  groups = NULL,
  lag_max = NULL,
  method = c("pearson", "ccf"),
  transform = c("none", "detrend", "diff"),
  time_step = NULL,
  min_obs = 10,
  prewhiten = FALSE,
  remove_shared = NULL
)
```

## Arguments

- data:

  a data frame, one row per unit per time point

- pairs:

  a formula \`y ~ x\`, a string \`"y ~ x"\`, or a list of these. Each
  side is one numeric or logical column.

- unit:

  column name(s) whose combination identifies a unit

- time:

  name of the time column (numeric, Date, POSIXct or difftime)

- groups:

  columns that describe each unit (treatment, replicate, ...); they must
  be constant within a unit and are carried to the output.

- lag_max:

  the largest lag, in time steps, for the whole dataset. \`NULL\` uses
  the \`stats::ccf()\` default for the median unit.

- method:

  \`"pearson"\` (default): Pearson correlation of the complete pairs at
  each lag, NA with fewer than \`min_obs\`. \`"ccf"\`: exactly
  \`stats::ccf(y, x, na.action = na.pass)\`, as in lifeTimes 0.1.

- transform:

  \`"none"\`, \`"detrend"\` (remove a least-squares line per unit and
  variable) or \`"diff"\` (first differences on the grid).

- time_step:

  the sampling interval in the units of \`as.numeric(time)\` (days for
  Date, seconds for POSIXct). \`NULL\` infers it.

- remove_shared:

  \`NULL\` (default) or column(s) defining strata of units that share an
  environment (e.g. \`"well"\`), constant within units. Removes the
  shared component before correlating: for each stratum, variable and
  time point, the mean of the \*other\* units of the stratum observed
  then (leave-one-out) is computed on the real time axis; each unit's
  series is regressed on it (with an intercept, so each unit has its own
  response size) and the residual is kept. Applied after \`transform\`
  and before \`prewhiten\`. Units in strata of fewer than 3 units get NA
  series, with a warning. The size of the shared part is kept: see
  Value.

- min_obs:

  a (unit, pair) with fewer time points where both variables are present
  is dropped, with a warning. Also the minimum number of complete pairs
  for a lag to have a Pearson r, and to be eligible as the peak in
  \[ccf_features()\].

- prewhiten:

  \`FALSE\` (default), \`TRUE\` or a whole number. Removes the
  autocorrelation of x before correlating: an autoregressive model is
  fitted to x in each (unit, pair), by Yule-Walker with the order chosen
  by AIC (\`TRUE\`, up to 10) or fixed (a number), and the same filter
  is applied to x and to y. Without it, a persistent x (rain in wet
  spells) gives correlation at negative lags and widens peaks. Applied
  after \`transform\`.

## Value

a data frame of class \`ccf_profiles\`, one row per (unit, pair, lag):
the unit and group columns, \`pair\`, \`y\`, \`x\`, \`lag\`,
\`lag_time\`, \`r\` and \`n\` (complete pairs at that lag). With
\`remove_shared\`, the attribute \`shared\` holds, per unit and
variable, \`shared_r2\` (share of the series' variance explained by the
leave-one-out stratum mean) and \`shared_beta\` (the unit's response to
it), and \`shared_coupling\` holds, per (unit, pair), \`raw_r0\` and
\`raw_peak_r\` computed without removal; \[ccf_features()\] joins both
in.

## Examples

``` r
p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                  groups = c("catchment", "season"), lag_max = 10)
#> Time step 1 (inferred from the data; set `time_step` to override). See ccf_grid() for how each unit was placed.
head(p)
#> <ccf_profiles> 1 unit(s), 1 pair(s), lags -10..10 (step 1), method = pearson, transform = none
#>                          key      catchment season            pair    y
#> 1 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#> 2 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#> 3 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#> 4 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#> 5 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#> 6 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#>          x lag lag_time            r  n
#> 1 rainfall -10      -10 -0.012371660 81
#> 2 rainfall  -9       -9 -0.027797629 82
#> 3 rainfall  -8       -8 -0.049777215 83
#> 4 rainfall  -7       -7 -0.028818934 84
#> 5 rainfall  -6       -6  0.001157398 85
#> 6 rainfall  -5       -5  0.016719955 86
```
