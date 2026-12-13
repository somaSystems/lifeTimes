# Compare observed features with the null

For each pair (and each combination of the \`by\` columns), computes a
summary of a feature over units (\`stat\`, default the mean), and the
same summary in each null replicate. Only units present in \`features\`
and in every replicate of \`null\` are used, so all summaries are over
the same units. With \[ccf_null()\]'s permutations, the p-value is exact
for units that are exchangeable within strata.

## Usage

``` r
ccf_compare(
  features,
  null,
  feature = "peak_r",
  by = NULL,
  stat = mean,
  alternative = c("two.sided", "greater", "less")
)
```

## Arguments

- features:

  output of \[ccf_features()\]

- null:

  output of \[ccf_null()\] with the same data and settings (a mismatch
  in \`lag_max\`, \`method\`, \`transform\`, \`min_obs\`, \`prewhiten\`,
  \`remove_shared\` or time step is an error)

- feature:

  the feature to compare, e.g. \`"peak_r"\`, \`"r0"\`, \`"asym"\`

- by:

  group columns to summarise within (default: none, i.e. per pair)

- stat:

  a function of a numeric vector giving one number; missing values are
  removed first

- alternative:

  \`"two.sided"\` (distance from the null mean), \`"greater"\` or
  \`"less"\`

## Value

one row per (\`by\`, pair): \`n_units\`, \`observed\`, \`null_mean\`,
\`null_sd\`, \`z\`, \`p\` = (1 + number of replicates at least as
extreme) / (1 + number of replicates), and \`n_rep\`.

## Examples

``` r
p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                  groups = c("catchment", "season"), lag_max = 10)
#> Time step 1 (inferred from the data; set `time_step` to override). See ccf_grid() for how each unit was placed.
nul <- ccf_null(rivers, flow ~ rainfall, unit = "key", time = "day",
                groups = c("catchment", "season"), lag_max = 10,
                n_rep = 19, seed = 1)
ccf_compare(ccf_features(p), nul, "peak_r", by = "catchment")
#>            catchment            pair feature n_units  observed  null_mean
#> 1     Ash at Mardock flow ~ rainfall  peak_r     136 0.4903654 0.15034956
#> 2 Thames at Kingston flow ~ rainfall  peak_r     136 0.4501298 0.08373516
#>      null_sd        z    p n_rep
#> 1 0.01684462 20.18542 0.05    19
#> 2 0.01594899 22.97291 0.05    19
```
