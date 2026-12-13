# Testing a difference

[`ccf_test()`](https://somasystems.github.io/lifeTimes/reference/ccf_test.md)
compares a feature between two groups and makes you say what the
independent units are. Correlations are bounded, so it works on Fisher’s
z (`atanh`) and reports group means back as r. It gives a t-test and a
permutation test side by side. The full script is
[docs/testing.R](https://github.com/somaSystems/lifeTimes/blob/main/docs/testing.R).

These examples use the same-day correlation, `r0`, rather than `peak_r`.
When a river has no real peak, `peak_r` picks the biggest wiggle of
noise, positive or negative, which splits a flat river’s seasons into
two clumps either side of zero. A fixed lag avoids that.

## Is coupling different between summer and winter in one river?

Each river has about 30 winters and 30 summers. Pairing them by year
(winter 2005 with summer 2005) lets differences between years cancel.

``` r

f <- ccf_features(p)  # profiles with groups = c("station", "season", "syear")
ccf_test(f[f$station == 50005, ], "r0", contrast = "season",
         levels = c("winter", "summer"), pair_by = "syear")
#> paired by syear: t-test and 9999 sign flips, on Fisher z
#>  level1 level2 n1 mean1 mean2 estimate conf_low conf_high     p_t p_perm
#>  winter summer 28 0.731 0.505    0.375    0.258     0.491 4.6e-07  1e-04
```

![Same-day r in winter and summer, one point per year, joined by
year](../reference/figures/river12_paired_seasons.png)

Same-day r in winter and summer, one point per year, joined by year

Grey lines join the winter and summer of the same year. The West Okement
couples less in summer, when dry soils absorb some of the rain (28
years, p \< 0.001). Ewelme Brook barely responds in either season (29
years, p = 0.13).

## Are groundwater-fed rivers less coupled than others?

Now each river is one unit (its mean same-day r), and rivers with
BFIHOST above 0.7 are compared with the rest.

![Mean same-day r for groundwater-fed and other rivers, one point per
river](../reference/figures/river13_groundwater_test.png)

Mean same-day r for groundwater-fed and other rivers, one point per
river

``` r

ccf_test(st, "r0", contrast = "groundwater", levels = c("yes", "no"))
#> independent units: Welch t-test and 9999 label shuffles, on Fisher z
#>  level1 level2  n1  n2 mean1 mean2 estimate     p_t p_perm
#>     yes     no 165 930 0.199 0.459   -0.295 6.4e-41  1e-04
ccf_test(st, "r0", contrast = "groundwater", levels = c("yes", "no"), block = "area")
#> independent units: Welch t-test and 9999 label shuffles within area, on Fisher z
```

The t-test’s p ≈ 10⁻⁴¹ treats 1,095 rivers as independent, and they are
not: neighbouring rivers share weather and geology. `block = "area"`
shuffles the groundwater label only among rivers in the same hydrometric
area, so groundwater rivers are compared with their neighbours. (It
warns that 83 areas hold only one kind of river; those add nothing to
the shuffle.) The difference holds (p \< 0.001, the smallest 9,999
shuffles can show), and that is the number to report, not 10⁻⁴¹.
Splitting at 0.7 also throws information away: the groundwater share as
a continuous measure gives Spearman ρ = −0.55 with same-day r.

The general rule: count the independent units correctly. Seasons of one
river are paired by year (`pair_by`); repeated measurements of one unit
are averaged first (`unit`); neighbouring units are compared within
blocks (`block`).
