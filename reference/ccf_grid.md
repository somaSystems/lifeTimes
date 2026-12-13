# How each unit is placed on the time grid

CCF lags are counted in time steps. \`ccf_grid()\` shows, for each unit,
how its observations were mapped onto steps, so that this can be checked
before (or after) computing profiles. The rules are in \`docs/SPEC.md\`,
section 2: one time step for the whole dataset (\`time_step\`, or
inferred from the gaps within units); each unit on its own grid from its
own first time point; missing frames inserted as \`NA\`.

## Usage

``` r
ccf_grid(data, unit, time, time_step = NULL)
```

## Arguments

- data:

  a data frame, one row per unit per time point

- unit:

  column name(s) whose combination identifies a unit

- time:

  name of the time column (numeric, Date, POSIXct or difftime)

- time_step:

  the sampling interval in the units of \`as.numeric(time)\` (days for
  Date, seconds for POSIXct). \`NULL\` infers it.

## Value

a data frame with one row per unit: the unit columns, \`n_obs\`,
\`n_grid\` (grid length), \`step\`, \`status\` (\`exact\`, \`approx\`,
\`irregular\` or \`single\`), \`inserted\` (missing time points filled
with \`NA\`), \`max_dev\` (largest deviation of a gap from a whole
number of steps), \`max_gap_steps\`, and \`typical_gap_steps\` (about 1
if the unit is sampled at the time step).

## Examples

``` r
g <- ccf_grid(rivers, unit = "key", time = "day")
table(g$status)
#> 
#> exact 
#>   272 
```
