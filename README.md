# lifeTimes

<img src="man/figures/lifeTimesLogo.png" align="right" width="140" />

Cross-correlation profiles and interpretable relationship features for paired biological time series, for example ERK activity and cell shape in single-cell tracks.

lifeTimes does one thing. For every unit (a cell, a track, a catchment-season) and every pair of variables, it:

1. puts the unit on an explicit time grid
2. computes the cross-correlation function (CCF)
3. reduces it to a few features with fixed definitions
4. compares them with a null in which units are shuffled

It has no dependencies beyond base R; the two plotting functions use ggplot2 if it is installed.

> Version 0.2 is a lean rewrite. The 0.1 interface (`lts_in()` and the summary tables) is at tag `v0.1.1`.

## Install

```r
remotes::install_github("somaSystems/lifeTimes", ref = "modernTimes")
```

## Example: rainfall leads river flow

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

Rain reaches the gauge after about a day in the small Ash catchment and two days in the Thames. This is a positive control with known physics, and it is one of the package's tests.

## Single-cell tracks (e.g. ERK vs morphology)

```r
# one row per cell per frame
p <- ccf_profiles(tracks,
                  pairs = list(erk ~ area, erk ~ speed),  # right-hand side leads at lag > 0
                  unit = c("well", "track"),              # the combination identifies a cell
                  time = "time_min",
                  groups = c("treatment", "replicate"),
                  lag_max = 10, transform = "detrend")
ccf_grid(tracks, unit = c("well", "track"), time = "time_min")   # check frame placement
f   <- ccf_features(p)
nul <- ccf_null(tracks, list(erk ~ area, erk ~ speed), unit = c("well", "track"),
                time = "time_min", groups = c("treatment", "replicate"),
                lag_max = 10, transform = "detrend", n_rep = 100, seed = 1)

# Is within-cell coupling stronger than between cells with the same history?
ccf_compare(f, nul, feature = "peak_r", by = "treatment")
```

`ccf_compare()` gives, per treatment and pair, the observed mean over cells, the null mean and SD over replicates, z, and a permutation p-value. Both sides use the same cells.

## Rivers: how rain becomes flow

lifeTimes measures how two time series are coupled. Each unit (here, one river in one season) gets a cross-correlation profile r(k), the correlation of flow k days later with today's rain. The peak's height gives the coupling strength, and the lag at the peak gives the delay. Data: NRFA daily flow and catchment rainfall for 1,095 UK rivers, 1990–2020, in 129,010 season-long units.

**Two rivers, one winter.** Left: daily rain (bars) and flow (line) over winter 2000–01, each scaled to its own maximum. Right: their profiles. The West Okement drains 13 km² of Dartmoor granite and jumps with every storm, so its profile has a tall, sharp peak at lag 0. The Dun at Hungerford drains 101 km² of chalk; rain soaks into the aquifer and the river barely notices, so its profile is low and flat.

![Rain and flow for two rivers, and their cross-correlation profiles](man/figures/story1_concept.png)

**Five shapes.** Each grey line is one river's profile, averaged over about 120 seasons; the coloured line is the cluster mean. Clustering on profile shape gives five groups:

| Cluster | Shape |
|---|---|
| C1 | flashy, peak on the same day |
| C2 | peak the next day |
| C3 | peak the next day, weaker |
| C4 | delayed, with a long tail |
| C5 | groundwater-fed (chalk), little response |

![Mean profile of each cluster](man/figures/story2_clusters.png)

**What sets the shape.** Geology sets the strength: coupling falls as the share of flow from groundwater (BFIHOST) rises (Spearman ρ = −0.59). Size sets the delay: bigger catchments respond later (ρ = 0.47 between catchment area and mean peak lag). Colours are the clusters above.

![Peak r against BFIHOST, and peak lag against catchment area](man/figures/story3_scatter.png)

**An independent check.** To test the clusters without lifeTimes, we computed 206 pairwise statistics per river with pyspi (Cliff, Fulcher et al. 2023) and took the first two principal components (27% and 25% of the variance). Coloured by the lifeTimes clusters, the rivers fall in the same order.

![The rivers in pyspi space, coloured by cluster](man/figures/story4_pyspi.png)

**When rain drives flow hardest.** `prewhiten = TRUE` separates real coupling from the persistence of rain spells. Each river is drawn in the panel of its strongest season; point size is how far that season's peak r sits above the river's mean over the four seasons. Grey points are all rivers; black points are major cities. Most rivers (667) couple hardest in winter. Autumn (242) dominates in Scotland and on the chalk of the southeast, summer (165) in urban and northeastern rivers, and spring (21) almost nowhere.

![Season of strongest coupling for each river](man/figures/story5_seasons_map.png)

**Is coupling changing?** Season-adjusted trend in peak r per decade, 1970–2024, for 917 rivers with near-complete records. Large points are significant at a false discovery rate of 5%: 75 rivers are strengthening and 20 weakening. Black points are major cities. Coupling is strengthening in Scotland and weakly weakening in the southeast. Most of the largest single changes are at reservoir-regulated or chalk rivers, where water management changed rather than rain.

![Trend in coupling, 1970–2024](man/figures/story6_trend_map.png)

## Cells: ERK and AKT

The data are ERK and AKT biosensor tracks from MCF10A cells under six growth factors plus a starved control (Jacques et al. 2021, CODEX); 5,661 cells have every frame of the analysis window. After pre-whitening, ERK and AKT move together within the same 5-minute frame. The blue curves are each cell's own ERK–AKT correlation at lag 0; median r is about 0.6 for the EGFR ligands (EGF 0.63, BTC 0.63, EPR 0.60), 0.49 for HGF, 0.53 for the control, and 0.33 for HRG and IGF. The grey curves come from `ccf_null()`, which pairs each cell's AKT with ERK from another cell in the same well: the coupling disappears. So the coupling sits inside each cell, not in the shared stimulus.

![ERK–AKT correlation per cell, observed and shuffled](man/figures/erk_coupling.png)

## Definitions

The full definitions are in [`docs/SPEC.md`](docs/SPEC.md).

**Lag convention.** For the pair `y ~ x`, r(k) = cor(y(t + k), x(t)). A peak at **k > 0 means x leads y**.

**Time grid.**
- One time step is used for the whole dataset: `time_step`, or inferred from the data.
- Each unit keeps its own start time, so cells imaged at stage positions a few seconds apart are not misaligned.
- Missing frames become NA, so one lag is one time step.
- Every rounding decision gives a warning, and `ccf_grid()` shows how each unit was placed.

**Estimator.**
- `method = "pearson"` (the default) correlates the complete pairs at each lag, so missing frames do not attenuate it.
- `method = "ccf"` is exactly `stats::ccf()`, as used in 0.1.x.

**Features (per unit and pair):**

| Feature | Meaning |
|---|---|
| `r0` | correlation at lag 0 |
| `peak_lag`, `peak_r`, `peak_time`, `peak_n` | the lag of the largest \|r\| among lags with at least `min_obs` pairs, r there (signed), and the pairs there |
| `pos_mean`, `neg_mean`, `asym` | mean r at positive and negative lags, and their difference (> 0: x leads y) |
| `central_mean` | mean r over the central quarter of lags |
| `n0` | complete pairs at lag 0 |
| `at_boundary` | the peak is at `lag_max`, so the true peak may lie beyond it |

**Short tracks.** A (unit, pair) with fewer than `min_obs` (default 10) time points where both variables are present is dropped, with a warning. A lag also needs `min_obs` complete pairs to have r and to count as the peak: with few pairs, |r| is large by chance.

**Trends.** With `transform = "none"`, a warning suggests `"detrend"` when strong linear trends are common, because shared trends inflate the CCF at every lag.

**Persistent drivers.** If x is autocorrelated (rain comes in wet spells), y correlates with x at negative lags too, and peaks look wider than the response really is. `prewhiten = TRUE` fits an autoregressive model to x in each unit and applies the same filter to x and y, so r measures the response of y to an unexpected pulse of x. Across 1,095 UK catchments this removed the rise before lag 0 and left the peak in place.

**Null.** `ccf_null()` permutes the x series among units within strata and recomputes the features.
- The permutation can leave a unit with its own x, so the observed pairing is one of the possibilities and `ccf_compare()` is an exact test for exchangeable units.
- Pairs are aligned on real time and use the time range the two units share, so a shared stimulus or drift stays in the null. For an exact test, crop the data to a time window that all units cover (you get a warning otherwise).
- Strata of fewer than 5 units give a warning: their p-values cannot be small.
- `seed` makes it reproducible and leaves your random number state as it was.
- Speed: about 3 s for profiles and 5 s per null replicate for 3,000 tracks of 200 frames with two pairs, so `n_rep = 100` takes several minutes.

## Development

- [`docs/SPEC.md`](docs/SPEC.md) defines every output.
- [`AGENTS.md`](AGENTS.md) lists the scientific invariants and the checks required for changes.
- [`docs/DEVLOG.md`](docs/DEVLOG.md) records decisions.
