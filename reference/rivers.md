# Daily rainfall and river flow: a positive control

Daily rainfall and flow for two English catchments, the Ash at Mardock
and the Thames at Kingston, June 1983 to May 2017, split into
catchment-season-year units of 91 days. Rain leads flow by about one day
in the small Ash catchment and about two in the Thames; the package
tests this.

## Usage

``` r
rivers
```

## Format

A data frame with 24,752 rows (272 units of 91 days) and 8 columns:

- key:

  unit: catchment, season and start year

- catchment:

  "Ash at Mardock" or "Thames at Kingston"

- season:

  spring, summer, autumn or winter

- year:

  the year in which the season starts (winter spans two)

- date:

  calendar date

- day:

  day within the season, 0 to 90

- rainfall:

  daily catchment rainfall in tenths of a millimetre (labelled cm in the
  source; it is exactly 10 times the NRFA catchment daily rainfall in
  mm)

- flow:

  daily mean flow, m^3/s

## Source

UK National River Flow Archive (NRFA, UKCEH): gauged daily flow and
catchment daily rainfall. The default data of lifeTimes 0.1
(\`data-raw/rain_flow_Thames_Ash.csv\`, built by \`data-raw/rivers.R\`).
