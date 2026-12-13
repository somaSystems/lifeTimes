# Relationship features from cross-correlation profiles

Reduces each (unit, pair) profile to features with fixed definitions
(\`docs/SPEC.md\`, section 6). L is \`lag_max\`.

## Usage

``` r
ccf_features(profiles)
```

## Arguments

- profiles:

  output of \[ccf_profiles()\] (rows may be filtered, but each kept
  profile must have all its lags)

## Value

a data frame with one row per (unit, pair): the unit and group columns,
\`pair\`, \`y\`, \`x\` and the features above. When the profiles were
computed with \`remove_shared\`, also \`raw_r0\` and \`raw_peak_r\`
(without removal), \`shared_r0\` = \`raw_r0\` - \`r0\` (the part of the
lag-0 coupling that is shared), and \`shared_r2_x\`, \`shared_r2_y\`,
\`shared_beta_x\`, \`shared_beta_y\` (see \[ccf_profiles()\]).

## Details

- r0:

  r at lag 0

- peak_lag, peak_r, peak_time, peak_n:

  the lag of the largest \|r\| among lags with at least \`min_obs\`
  complete pairs (ties: the smaller \|k\|, then the more negative k), r
  there with its sign, the lag in time units, and the number of pairs
  there

- pos_mean, neg_mean, asym:

  mean r over lags 1..L and -L..-1, and their difference (\> 0: x leads
  y)

- central_mean:

  mean r over \|k\| \<= max(1, floor(L / 4 + 0.5))

- n0:

  complete pairs at lag 0

- at_boundary:

  the peak is at the outermost lag that could be the peak (L, or less
  where outer lags have too few pairs): the true peak may lie beyond it

## Examples

``` r
p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                  groups = c("catchment", "season"), lag_max = 10)
#> Time step 1 (inferred from the data; set `time_step` to override). See ccf_grid() for how each unit was placed.
f <- ccf_features(p)
aggregate(peak_lag ~ catchment, f, median)
#>            catchment peak_lag
#> 1     Ash at Mardock        1
#> 2 Thames at Kingston        2
```
