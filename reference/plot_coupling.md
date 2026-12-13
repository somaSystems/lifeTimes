# Plot the coupling plane

Asymmetry (x axis: mean r at positive minus negative lags; \> 0 means x
leads y) against peak r (y axis, signed), one point per (unit, pair).

## Usage

``` r
plot_coupling(features, colour = NULL, facet = NULL)
```

## Arguments

- features:

  output of \[ccf_features()\]

- colour:

  a column name to colour by

- facet:

  column name(s) to facet by (pairs are always faceted when there is
  more than one)

## Value

a ggplot object

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                    groups = c("catchment", "season"), lag_max = 10)
  plot_coupling(ccf_features(p), colour = "catchment")
}
#> Time step 1 (inferred from the data; set `time_step` to override). See ccf_grid() for how each unit was placed.
```
