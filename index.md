# reverbr

Cross-correlation profiles and interpretable relationship features for
paired time series, for example rainfall and river flow, or two signals
in a tracked cell.

**Two time series in → their coupling in time out:** how strongly they
move together, and which leads by how long.

reverbr grew out of discussions with Adam Tyson, Chris Bakal and Chris
Dunsby.

![Daily rain and flow for one river, and its cross-correlation
profile](reference/figures/river0_ccf.png)

Daily rain and flow for one river, and its cross-correlation profile

One river, one winter: from raw data to a cross-correlation profile.
Left: daily rain (bars) and flow (line) for the West Okement on
Dartmoor, winter 2000–01, each scaled to its own maximum. Right: r(k),
the correlation of flow k days later with today’s rain. The tall bar at
k = 0 says flow rises the same day it rains.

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

reverbr does one thing. For every unit (a cell, a track, a
catchment-season) and every pair of variables, it:

1.  puts the unit on an explicit time grid
2.  computes the cross-correlation function (CCF)
3.  reduces it to a few features with fixed definitions
4.  compares them with a null in which units are shuffled

It has no dependencies beyond base R; the two plotting functions use
ggplot2 if it is installed.

On this page: [How rain becomes flow](#how-rain-becomes-flow) ·
[Next](#next) · [Install](#install) ·
[Example](#example-rainfall-leads-river-flow)

## How rain becomes flow

reverbr measures how two time series are coupled. Each unit (here, one
river in one season) gets a cross-correlation profile r(k), the
correlation of flow k days later with today’s rain. The peak’s height
gives the coupling strength, and the lag at the peak gives the delay.
Data: NRFA daily flow and catchment rainfall for 1,095 UK rivers,
1990–2020, in 129,010 season-long units.

### Rain and flow

Left: daily rain (bars) and flow (line) over winter 2000–01, each scaled
to its own maximum. Right: their profiles. Both catchments are 13 km².
The West Okement runs off Dartmoor granite and jumps with every storm,
so its profile has a tall, sharp peak at lag 0. Ewelme Brook is fed by
chalk springs: rain soaks into the aquifer, the flow rises slowly all
winter and ignores individual storms, so its profile is flat.

![Rain and flow for two rivers, and their cross-correlation
profiles](reference/figures/river1_concept.png)

Rain and flow for two rivers, and their cross-correlation profiles

### Building up

Left: the West Okement’s profile for one season, winter 2000–01. Middle:
all 118 of its seasons, 1990–2020 (grey), and their mean (blue). Right:
the mean profile of every one of the 1,095 rivers (grey), with the West
Okement in blue. Each river’s mean profile is what gets clustered.

![One season, every season of one river, every
river](reference/figures/river2_buildup.png)

One season, every season of one river, every river

### Five shapes

Each grey line is one river’s mean profile; the coloured line is the
cluster mean. Clustering on profile shape gives five groups:

| Cluster | Shape                                                    | Rivers |
|---------|----------------------------------------------------------|--------|
| C1      | flashy, peak on the same day                             | 140    |
| C2      | peak the next day                                        | 417    |
| C3      | peak the next day, weaker                                | 241    |
| C4      | delayed, with a long tail                                | 197    |
| C5      | little response: groundwater-fed or reservoir-controlled | 100    |

![Mean profile of each cluster](reference/figures/river3_clusters.png)

Mean profile of each cluster

### Where the clusters are

C1 (flashy) sits in the western uplands and in urban London; C2 is
everywhere; C3 is mostly the Midlands, East Anglia and eastern Scotland;
C4 (delayed) is Wales, the Welsh Marches and the Southwest. C5 is the
southern and eastern chalk (75 rivers with BFIHOST above 0.7), plus 11
reservoir outflows such as Clywedog, Tryweryn, Vyrnwy and the North Tyne
below Kielder.

![The rivers of each cluster on the
map](reference/figures/river4_cluster_map.png)

The rivers of each cluster on the map

### What sets the shape

Geology sets the strength: coupling falls as the share of flow from
groundwater (BFIHOST) rises (Spearman ρ = −0.59). Size sets the delay:
bigger catchments respond later (ρ = 0.47 between catchment area and
mean peak lag). Colours are the clusters above.

![Peak r against BFIHOST, and peak lag against catchment
area](reference/figures/river5_drivers.png)

Peak r against BFIHOST, and peak lag against catchment area

### Comparison with pyspi

pyspi (Cliff, Fulcher et al. 2023) computes over 200 pairwise
statistics. On the same rivers, it orders them as the reverbr clusters
do, and it predicts catchment properties better (groundwater share R²
0.60 vs 0.48). reverbr reports a few readable features (lag, strength)
and tests them against units that share an environment.

![The rivers in pyspi space, coloured by
cluster](reference/figures/river6_pyspi.png)

The rivers in pyspi space, coloured by cluster

### Clusters and seasons

We used `prewhiten = TRUE` to account for runs of wet days. Left: mean
peak r per season for each cluster. Right: the share of each cluster’s
rivers by the season in which they couple hardest (χ² = 173, p \<
10⁻¹⁵). The slow clusters (C3, C4) are winter rivers: in spring and
summer, dry soils absorb the rain. The flashy cluster (C1) stays coupled
all year, and a third of its rivers peak in summer, when storms still
reach the channel. C5 almost stops responding in summer and peaks in
autumn, when groundwater and reservoirs refill.

![Coupling by season for each
cluster](reference/figures/river7_cluster_season.png)

Coupling by season for each cluster

### When rain drives flow hardest

Each river is drawn in the panel of its strongest season; point size is
how far that season’s peak r sits above the river’s mean over the four
seasons. Most rivers (667) couple hardest in winter. Autumn (242)
dominates in Scotland and on the chalk of the southeast, summer (165) in
urban and northeastern rivers, and spring (21) almost nowhere.

![Season of strongest coupling for each
river](reference/figures/river8_seasons_map.png)

Season of strongest coupling for each river

### Is coupling changing?

Season-adjusted trend in peak r per decade, 1970–2024, for 917 rivers
with near-complete records. Large points are significant at a false
discovery rate of 5%: 75 rivers are strengthening and 20 weakening.
Coupling is strengthening in Scotland and weakly weakening in the
southeast. Most of the largest single changes are at reservoir-regulated
or chalk rivers, where water management changed rather than rain.

![Trend in coupling, 1970–2024](reference/figures/river9_trend_map.png)

Trend in coupling, 1970–2024

### How far does one river predict another?

Daily flow, 1995–2024, for 1,053 rivers: about 550,000 pairs of gauges
on different rivers. Left: median correlation (band: interquartile
range) against distance, for wet or dry spells (log flow against its
normal for the day of the year) and for daily rises and falls
(day-to-day change in log flow). Spells stay correlated above 0.5 out to
178 km; daily changes only to 59 km. Right: daily changes by season. The
range is 88 km in winter, when rain comes in large fronts, and 33 km in
summer, when storms are local. The nearest gauge on another river is
typically 6 km away and correlates at r = 0.77; each river’s best
neighbour explains about 74% of its daily variation. Where one of a
nearby pair leads by a day or two, it is the western one two times in
three: weather moves east.

![Correlation between rivers against distance, overall and by
season](reference/figures/river10_neighbours.png)

Correlation between rivers against distance, overall and by season

### Where neighbours fail

For each river, the mean over its neighbours within 60 km of the
observed correlation minus the typical correlation at that distance.
Blue rivers are predicted better than distance alone suggests: the wet
west, where rivers share the same frontal rain. Pink rivers are
predicted worse: chalk streams, urban rivers and, worst of all,
reservoir outflows (Clywedog, Tryweryn, the North Tyne below Kielder,
the Lower Bann below Lough Neagh), whose flow is set by groundwater or
dam releases rather than by the rain their neighbours get. Some close
pairs are a tributary and the river it feeds; without catchment
boundaries these are not separated out.

![How much better or worse each river is predicted by its neighbours
than distance suggests](reference/figures/river11_exceptions_map.png)

How much better or worse each river is predicted by its neighbours than
distance suggests

**Prewhitening.** We used the original rainfall and flow records for the
opening examples, the five river groups and their map. For the seasonal
comparisons and long-term trends, we prewhitened both series using a
filter fitted to rainfall. We kept the original group assignments.

## Next

- [Is it
  real?](https://somasystems.github.io/reverbr/articles/is-it-real.md):
  shared environment and slow series, and what to do about them.
- [Testing a
  difference](https://somasystems.github.io/reverbr/articles/testing.md):
  comparing coupling between seasons or groups of rivers, counting
  independent units correctly.
- [Reference](https://somasystems.github.io/reverbr/reference/index.md):
  every function.
- The river story above is also on [its own
  page](https://somasystems.github.io/reverbr/articles/rivers.md), to
  link to directly.

## Install

``` r

remotes::install_github("somaSystems/reverbr")
```

## Example: rainfall leads river flow

``` r

library(reverbr)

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

> reverbr was called lifeTimes until version 0.2, a lean rewrite. The
> 0.1 interface (`lts_in()` and the summary tables) is at tag `v0.1.1`.
