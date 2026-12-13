# Test a difference in a feature between two groups

Compares a feature (e.g. \`peak_r\`) between the two levels of
\`contrast\`, counting independent units correctly.

## Usage

``` r
ccf_test(
  features,
  feature = "peak_r",
  contrast,
  levels = NULL,
  unit = NULL,
  pair_by = NULL,
  block = NULL,
  transform = c("fisher", "none"),
  n_perm = 9999,
  seed = NULL
)
```

## Arguments

- features:

  output of \[ccf_features()\] or any data frame with the columns named
  below

- feature:

  the numeric column to compare

- contrast:

  the column whose two levels are compared

- levels:

  the two levels, in order (difference = first - second); default: the
  two levels present

- unit:

  column(s) identifying independent units; rows are averaged within
  (unit, level). Default: each row is a unit. Ignored with \`pair_by\`.

- pair_by:

  column(s) that pair an observation of the first level with one of the
  second (e.g. \`"syear"\`); rows are averaged within (pair, level) and
  incomplete pairs are dropped

- block:

  column(s) within which labels are shuffled (between-group test only);
  must be constant within units

- transform:

  \`"fisher"\` (default: \`atanh\`, values clamped to \|r\| \< 1) or
  \`"none"\`

- n_perm:

  number of permutations

- seed:

  an integer for reproducibility; the caller's random number state is
  restored afterwards

## Value

a one-row data frame of class \`ccf_test\`: \`feature\`, \`level1\`,
\`level2\`, \`mean1\`, \`mean2\` (group means, back-transformed),
\`estimate\` (difference in means on the analysis scale), \`conf_low\`,
\`conf_high\` (95% t interval), \`n1\`, \`n2\` (independent units, or
pairs), \`p_t\`, \`p_perm\`, \`method\`.

## Details

- Rows are first averaged within each independent unit and group
  (\`unit\`), so repeated measurements of one unit count once.

- With \`pair_by\`, the two groups are paired (e.g. winter and summer of
  the same year): the test is on the within-pair differences, by a
  paired t-test and by random sign flips.

- Without \`pair_by\`, the groups are independent: Welch's t-test, and a
  permutation test that shuffles the group labels among units, only
  within \`block\` if given (e.g. hydrometric area), so that units are
  compared with their neighbours.

When \`feature\` is \`"peak_r"\` and the peaks of a group are scattered
across lags (interquartile range of \`peak_lag\` above half of
\`lag_max\`), there is probably no real peak, and \`peak_r\` is the
largest wiggle of noise, positive or negative. A warning then suggests
\`r0\` or another fixed lag.

Correlations are bounded, so by default they are analysed on Fisher's z
scale (\`atanh\`); group means are reported back on the r scale.

## Examples

``` r
p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                  groups = c("catchment", "season", "year"), lag_max = 10)
#> Time step 1 (inferred from the data; set `time_step` to override). See ccf_grid() for how each unit was placed.
f <- ccf_features(p)
ash <- f[f$catchment == "Ash at Mardock", ]
ccf_test(ash, "peak_r", contrast = "season", levels = c("winter", "summer"),
         pair_by = "year", seed = 1)
#> paired by year: t-test and 9999 sign flips, on Fisher z
#>  feature level1 level2 n1 n2 mean1 mean2 estimate conf_low conf_high      p_t
#>   peak_r winter summer 34 34 0.667 0.373    0.414    0.261     0.566 3.88e-06
#>  p_perm
#>   1e-04
```
