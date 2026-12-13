# Plot cross-correlation profiles

One thin line per unit and the mean r at each lag (per colour group) as
a thick line. A peak right of the vertical line (lag \> 0) means x leads
y.

## Usage

``` r
plot_ccf(profiles, facet = NULL, colour = NULL, pair = NULL)
```

## Arguments

- profiles:

  output of \[ccf_profiles()\]

- facet:

  column name(s) to facet by (pairs are always faceted when there is
  more than one)

- colour:

  a column name to colour by

- pair:

  which pair(s) to show; default all

## Value

a ggplot object

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                    groups = c("catchment", "season"), lag_max = 10)
  plot_ccf(p, facet = "season", colour = "catchment")
}
#> Time step 1 (inferred from the data; set `time_step` to override). See ccf_grid() for how each unit was placed.
```
