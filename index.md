# reverb

Cross-correlation profiles and interpretable relationship features for
paired time series, for example rainfall and river flow, or two signals
in a tracked cell.

reverb does one thing. For every unit (a cell, a track, a
catchment-season) and every pair of variables, it:

1.  puts the unit on an explicit time grid
2.  computes the cross-correlation function (CCF)
3.  reduces it to a few features with fixed definitions
4.  compares them with a null in which units are shuffled

It has no dependencies beyond base R; the two plotting functions use
ggplot2 if it is installed.

This example uses daily rainfall and river flow from the [UK National
River Flow Archive](https://nrfa.ceh.ac.uk/) to compare the connection
between rainfall and river flow in different rivers and catchments in
the United Kingdom.

![The West Okement and Ewelme Brook catchments from
above](reference/figures/river0_aerial.png)

The West Okement and Ewelme Brook catchments from above

Two catchments of the same size (13 km²), at the same scale. Left: the
West Okement, granite moor on Dartmoor. Right: Ewelme Brook, chalk
farmland in the Chilterns. White line: catchment boundary; dot: flow
gauge; bar: 1 km. Sentinel-2, summer 2025 (contains modified Copernicus
Sentinel data 2025); boundaries from the UK National River Flow Archive.

## Read more

- [Rainfall and river
  flow](https://somasystems.github.io/reverb/articles/rivers.md): the
  full worked example, from two rivers to 1,095.
- [Is it
  real?](https://somasystems.github.io/reverb/articles/is-it-real.md):
  shared environment and slow series, and what to do about them.
- [Testing a
  difference](https://somasystems.github.io/reverb/articles/testing.md):
  comparing coupling between seasons or groups of rivers, counting
  independent units correctly.
- [Reference](https://somasystems.github.io/reverb/reference/index.md):
  every function.

## Install

``` r

remotes::install_github("somaSystems/reverb")
```

## Example: rainfall leads river flow

``` r

library(reverb)

p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
                  groups = c("catchment", "season"))
f <- ccf_features(p)
aggregate(peak_lag ~ catchment, f, median)
#>            catchment peak_lag
#> 1     Ash at Mardock        1
#> 2 Thames at Kingston        2

plot_ccf(p, facet = "season", colour = "catchment")
plot_coupling(f, colour = "catchment", facet = "season")
```

Rain reaches the gauge after about a day in the small Ash catchment and
two days in the Thames. This is a positive control with known physics,
and it is one of the package’s tests.

> reverb was called lifeTimes until version 0.2, a lean rewrite. The 0.1
> interface (`lts_in()` and the summary tables) is at tag `v0.1.1`.
