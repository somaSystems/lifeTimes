#' Daily rainfall and river flow: a positive control
#'
#' Daily rainfall and flow for two English catchments, the Ash at Mardock and
#' the Thames at Kingston, June 1983 to May 2017, split into
#' catchment-season-year units of 91 days. Rain leads flow by about one day in
#' the small Ash catchment and about two in the Thames; the package tests
#' this.
#'
#' @format A data frame with 24,752 rows (272 units of 91 days) and 8
#'   columns:
#' \describe{
#'   \item{key}{unit: catchment, season and start year}
#'   \item{catchment}{"Ash at Mardock" or "Thames at Kingston"}
#'   \item{season}{spring, summer, autumn or winter}
#'   \item{year}{the year in which the season starts (winter spans two)}
#'   \item{date}{calendar date}
#'   \item{day}{day within the season, 0 to 90}
#'   \item{rainfall}{daily rainfall, as recorded in the source data (labelled
#'     cm there; the magnitudes suggest a finer unit, so treat it as relative)}
#'   \item{flow}{daily mean flow, m^3/s}
#' }
#' @source The default data of lifeTimes 0.1 (`data-raw/rain_flow_Thames_Ash.csv`,
#'   built by `data-raw/rivers.R`).
"rivers"
