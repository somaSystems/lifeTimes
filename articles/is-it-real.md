# Is it real?

Two things make a cross-correlation look stronger than it is.

## Shared environment

Neighbouring rivers get much the same rain, so a river can look coupled
to rain that is not really “its own”.
[`ccf_null()`](https://somasystems.github.io/lifeTimes/reference/ccf_null.md)
pairs each unit’s y with the x of *another* unit from the same stratum,
and
[`ccf_compare()`](https://somasystems.github.io/lifeTimes/reference/ccf_compare.md)
asks whether units are more coupled to themselves than to their
neighbours:

``` r

nul <- ccf_null(rivers, flow ~ rainfall, unit = "key", time = "day",
                groups = c("catchment", "season"), n_rep = 19, seed = 1)
ccf_compare(f, nul, "peak_r", by = "catchment")
```

To take the shared part out instead of testing against it,
`remove_shared = "region"` (any column grouping units that share an
environment) regresses each unit on the mean of the other units in its
group and correlates what is left.
[`ccf_features()`](https://somasystems.github.io/lifeTimes/reference/ccf_features.md)
reports how much was shared (`shared_r0`, `shared_r2_x`, `shared_r2_y`).
For UK rivers grouped by hydrometric area, about 90% of daily rain is
shared with the area, and a river’s own deviation in rain still drives
its own deviation in flow (peak r about 0.3).

## Slow, persistent series

Two independent series that each change slowly correlate by chance.
Share of independent AR(1) pairs (90 points) with a “significant” lag-0
correlation at the 5% level
([script](https://github.com/somaSystems/lifeTimes/blob/main/docs/false_positives.R)):

| Persistence (AR coefficient) | Plain CCF | `prewhiten = TRUE` |
|------------------------------|-----------|--------------------|
| 0                            | 5%        | 5%                 |
| 0.5                          | 12%       | 5%                 |
| 0.8                          | 34%       | 6%                 |
| 0.95                         | 61%       | 5%                 |

`prewhiten = TRUE` filters out each series’ own persistence before
correlating.
