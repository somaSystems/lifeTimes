# lifeTimes

<img src="man/figures/lifeTimesLogo.png" align="right" width="140" />

[your words: the question lifeTimes answers, e.g. when one signal moves, how long until another follows, and how strongly?]

[your words: why you built it, and who it is for.]

For every unit (a cell, a river season) and every pair of variables, lifeTimes computes the cross-correlation: the correlation of y with x shifted by k time steps. The peak of that curve gives two readable numbers, the **lag** (how long y takes to follow x) and the **strength** (how closely it follows). It then tests whether that coupling is stronger than between units that share the same environment.

It needs only base R; plots use ggplot2 if installed.

## The idea in one figure

Left: daily rain and flow for two rivers. Right: their cross-correlation. The West Okement (Dartmoor granite) answers every storm the same day: a tall, sharp peak at lag 0. The Dun (chalk) barely notices rain: a low, flat curve.

![Rain and flow for two rivers, and their cross-correlation profiles](man/figures/river1_concept.png)

A peak at lag k > 0 means x leads y by k steps.

## Install

```r
remotes::install_github("somaSystems/lifeTimes", ref = "modernTimes")
```

## Quick start

`rivers` is a small bundled dataset: daily rain and flow for two catchments over many seasons.

```r
library(lifeTimes)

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

Rain reaches the gauge after about a day in the small Ash and two days in the Thames.

## Is it real?

Two things make a cross-correlation look stronger than it is.

**Shared environment.** Two units can move together because both respond to the same thing (the same stimulus, the same weather), not because one drives the other. `ccf_null()` pairs each unit's y with the x of *another* unit from the same stratum, and `ccf_compare()` asks whether units are more coupled to themselves than to their neighbours:

```r
nul <- ccf_null(rivers, flow ~ rainfall, unit = "key", time = "day",
                groups = c("catchment", "season"), n_rep = 19, seed = 1)
ccf_compare(f, nul, "peak_r", by = "catchment")
```

In ERK and AKT biosensor tracks, each cell's own coupling (blue) is strong; paired with another cell from the same well (grey), it disappears. The coupling is inside each cell.

![ERK–AKT correlation per cell, observed and shuffled](man/figures/erk_coupling.png)

To take the shared part out instead of testing against it, `remove_shared = "well"` regresses each unit on the mean of the other units in its stratum and correlates what is left. `ccf_features()` then reports how much was shared (`shared_r0`, `shared_r2_x`, `shared_r2_y`). In the ERK–AKT cells only 1–5% of each signal is shared with the well, so the coupling barely changes.

**Slow, persistent series.** Two independent series that each change slowly correlate by chance. Share of independent AR(1) pairs (90 points) with a "significant" lag-0 correlation at the 5% level ([script](docs/false_positives.R)):

| Persistence (AR coefficient) | Plain CCF | `prewhiten = TRUE` |
|---|---|---|
| 0 | 5% | 5% |
| 0.5 | 12% | 5% |
| 0.8 | 34% | 6% |
| 0.95 | 61% | 5% |

`prewhiten = TRUE` filters out each series' own persistence before correlating.

## Case study: cells

ERK and AKT biosensor tracks from MCF10A cells under six growth factors and a starved control (Jacques et al. 2021); 5,661 cells. After pre-whitening, ERK and AKT move together within the same 5-minute frame: median lag-0 r is about 0.6 for the EGFR ligands (EGF, BTC, EPR), 0.5 for HGF and the control, and 0.33 for HRG and IGF. The swap null removes it (figure above).

## Case study: rivers

Daily rain and flow for 1,095 UK rivers, 1990–2020. Each river's mean profile falls into one of five shapes, from flashy (same-day peak) to groundwater-fed (almost no response).

![Mean profile of each cluster](man/figures/river3_clusters.png)

The shapes follow geology and size: flashy rivers in the western uplands, delayed ones in Wales and the Southwest, unresponsive ones on the southern chalk and below reservoirs.

![The rivers of each cluster on the map](man/figures/river4_cluster_map.png)

pyspi (Cliff, Fulcher et al. 2023) computes over 200 pairwise statistics. On the same rivers, it orders them as the lifeTimes clusters do, and it predicts catchment properties better (groundwater share R² 0.60 vs 0.48). lifeTimes reports a few readable features (lag, strength) and tests them against units that share an environment.

![The rivers in pyspi space, coloured by cluster](man/figures/river6_pyspi.png)

The full story (seasons, trends, how far one river predicts its neighbours): [docs/rivers.md](docs/rivers.md).

## More

- [docs/definitions.md](docs/definitions.md): the time grid, estimators, features and null, in plain terms.
- [docs/SPEC.md](docs/SPEC.md): the exact definition of every output.
- [docs/DEVLOG.md](docs/DEVLOG.md): decisions.
- [AGENTS.md](AGENTS.md): the scientific invariants and checks required for changes.
- Version 0.2 is a lean rewrite; the 0.1 interface (`lts_in()`) is at tag `v0.1.1`.
