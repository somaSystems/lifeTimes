# Null features from permuted units

In each replicate, the x series are permuted among the units of each
stratum (a uniformly random permutation, so a unit can keep its own x),
each unit's y is paired with the x it received, and the features are
recomputed. The observed pairing is one of the permutations, so for
units that are exchangeable within strata, \[ccf_compare()\] gives an
exact test of whether within-unit coupling is stronger than coupling
between units with the same history (same treatment, same imaging
session...).

## Usage

``` r
ccf_null(
  data,
  pairs,
  unit,
  time,
  groups = NULL,
  strata = groups,
  n_rep = 100,
  seed = NULL,
  ...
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

- strata:

  columns within which units are permuted; default \`groups\`. Must be
  constant within units.

- n_rep:

  number of replicates

- seed:

  an integer for reproducibility; the caller's random number state is
  restored afterwards. \`NULL\` uses the current state.

- ...:

  \`lag_max\`, \`method\`, \`transform\`, \`time_step\`, \`min_obs\`,
  \`prewhiten\`, \`remove_shared\`, as in \[ccf_profiles()\]. Use the
  same values as for the observed profiles.

## Value

the features (as \[ccf_features()\]) of the permuted pairs, with columns
\`rep\`, \`donor\` (the unit whose x was used), \`self\` (the unit kept
its own x) and \`n_overlap\` (time points the two units share).

## Details

Pairs are aligned on real time: y of unit i at time t is paired with x
of unit j at the same time t, so a shared stimulus or drift is kept in
the null. Only the time range the two units share is used. With
\`remove_shared\`, each unit's series is residualised first (as in
\[ccf_profiles()\]), and the null pairs residual y of one unit with
residual x of another.

## Examples

``` r
nul <- ccf_null(rivers, flow ~ rainfall, unit = "key", time = "day",
                groups = c("catchment", "season"), lag_max = 10,
                n_rep = 5, seed = 1)
head(nul)
#>                          key      catchment season            pair    y
#> 1 Ash at Mardock autumn 1983 Ash at Mardock autumn flow ~ rainfall flow
#> 2 Ash at Mardock autumn 1984 Ash at Mardock autumn flow ~ rainfall flow
#> 3 Ash at Mardock autumn 1985 Ash at Mardock autumn flow ~ rainfall flow
#> 4 Ash at Mardock autumn 1986 Ash at Mardock autumn flow ~ rainfall flow
#> 5 Ash at Mardock autumn 1987 Ash at Mardock autumn flow ~ rainfall flow
#> 6 Ash at Mardock autumn 1988 Ash at Mardock autumn flow ~ rainfall flow
#>          x          r0 peak_lag     peak_r peak_time peak_n     pos_mean
#> 1 rainfall -0.07506941       -8 -0.2246745        -8     83 -0.021481629
#> 2 rainfall  0.06836919       -2  0.5591517        -2     89 -0.114134801
#> 3 rainfall -0.01877240       -6  0.1602394        -6     85 -0.004361981
#> 4 rainfall -0.11193688       10  0.4142626        10     81  0.026585073
#> 5 rainfall -0.10962092       -8  0.3274117        -8     83 -0.052028863
#> 6 rainfall  0.13100357       -4  0.5941167        -4     87  0.094909014
#>      neg_mean        asym central_mean n0 at_boundary rep
#> 1 -0.12897598  0.10749435 -0.081834436 91       FALSE   1
#> 2  0.21178833 -0.32592313  0.152071205 91       FALSE   1
#> 3  0.06376372 -0.06812570  0.004301968 91       FALSE   1
#> 4 -0.07435144  0.10093651 -0.106525174 91        TRUE   1
#> 5  0.04120719 -0.09323606 -0.079241332 91       FALSE   1
#> 6  0.04081801  0.05409101  0.094313064 91       FALSE   1
#>                        donor  self n_overlap
#> 1 Ash at Mardock autumn 1986 FALSE        91
#> 2 Ash at Mardock autumn 1983 FALSE        91
#> 3 Ash at Mardock autumn 1984 FALSE        91
#> 4 Ash at Mardock autumn 2011 FALSE        91
#> 5 Ash at Mardock autumn 2005 FALSE        91
#> 6 Ash at Mardock autumn 1993 FALSE        91
```
