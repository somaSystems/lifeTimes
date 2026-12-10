# Plots (SPEC section 9). ggplot2 is in Suggests.

lt_need_ggplot <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("This plot needs the ggplot2 package: install.packages(\"ggplot2\").", call. = FALSE)
  }
}

lt_check_cols <- function(df, cols, what) {
  absent <- setdiff(cols, names(df))
  if (length(absent)) stop("`", what, "` column(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
}

#' Plot cross-correlation profiles
#'
#' One thin line per unit and the mean r at each lag (per colour group) as a
#' thick line. A peak right of the vertical line (lag > 0) means x leads y.
#'
#' @param profiles output of [ccf_profiles()]
#' @param facet column name(s) to facet by (pairs are always faceted when
#'   there is more than one)
#' @param colour a column name to colour by
#' @param pair which pair(s) to show; default all
#' @return a ggplot object
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                     groups = c("catchment", "season"), lag_max = 10)
#'   plot_ccf(p, facet = "season", colour = "catchment")
#' }
#' @export
plot_ccf <- function(profiles, facet = NULL, colour = NULL, pair = NULL) {
  lt_need_ggplot()
  if (!inherits(profiles, "ccf_profiles")) stop("`profiles` must be the output of ccf_profiles().", call. = FALSE)
  lt_check_cols(profiles, c(facet, colour), "facet/colour")
  if (length(colour) > 1) stop("`colour` must be one column name.", call. = FALSE)
  d <- as.data.frame(profiles)
  if (!is.null(pair)) {
    if (!all(pair %in% d$pair)) stop("Unknown pair(s): ", paste(setdiff(pair, d$pair), collapse = ", "), call. = FALSE)
    d <- d[d$pair %in% pair, , drop = FALSE]
  }
  unit <- attr(profiles, "unit")
  d$.unit <- paste(lt_key(d, unit), d$pair, sep = "\t")
  fcols <- unique(c(if (length(unique(d$pair)) > 1) "pair", facet))
  gcols <- unique(c(fcols, colour, "lag"))
  mkey <- lt_key(d, gcols)
  mean_r <- tapply(d$r, mkey, function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE))
  m <- d[!duplicated(mkey), gcols, drop = FALSE]
  m$r <- as.numeric(mean_r[lt_key(m, gcols)])
  m$.grp <- if (length(c(fcols, colour))) lt_key(m, c(fcols, colour)) else "all"
  d$.col <- if (is.null(colour)) factor("all") else as.factor(d[[colour]])
  m$.col <- if (is.null(colour)) factor("all") else factor(m[[colour]], levels = levels(d$.col))
  .data <- ggplot2::.data
  g <- ggplot2::ggplot(d, ggplot2::aes(x = .data$lag, y = .data$r)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey50", linetype = 2) +
    ggplot2::geom_line(ggplot2::aes(group = .data$.unit, colour = .data$.col), alpha = 0.15, na.rm = TRUE) +
    ggplot2::geom_line(data = m, ggplot2::aes(group = .data$.grp, colour = .data$.col), linewidth = 1.1, na.rm = TRUE) +
    ggplot2::labs(x = paste0("lag (steps of ", signif(attr(profiles, "step"), 4), "; > 0: x leads y)"),
                  y = "r", colour = colour) +
    ggplot2::theme_minimal()
  if (is.null(colour)) g <- g + ggplot2::scale_colour_manual(values = "black", guide = "none")
  if (length(fcols)) g <- g + ggplot2::facet_wrap(fcols)
  g
}

#' Plot the coupling plane
#'
#' Asymmetry (x axis: mean r at positive minus negative lags; > 0 means x
#' leads y) against peak r (y axis, signed), one point per (unit, pair).
#'
#' @param features output of [ccf_features()]
#' @param colour a column name to colour by
#' @param facet column name(s) to facet by (pairs are always faceted when
#'   there is more than one)
#' @return a ggplot object
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                     groups = c("catchment", "season"), lag_max = 10)
#'   plot_coupling(ccf_features(p), colour = "catchment")
#' }
#' @export
plot_coupling <- function(features, colour = NULL, facet = NULL) {
  lt_need_ggplot()
  lt_check_cols(features, c("asym", "peak_r", "pair"), "features")
  lt_check_cols(features, c(facet, colour), "facet/colour")
  if (length(colour) > 1) stop("`colour` must be one column name.", call. = FALSE)
  d <- as.data.frame(features)
  d$.col <- if (is.null(colour)) factor("all") else as.factor(d[[colour]])
  fcols <- unique(c(if (length(unique(d$pair)) > 1) "pair", facet))
  .data <- ggplot2::.data
  g <- ggplot2::ggplot(d, ggplot2::aes(x = .data$asym, y = .data$peak_r, colour = .data$.col)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70") +
    ggplot2::geom_vline(xintercept = 0, colour = "grey70") +
    ggplot2::geom_point(alpha = 0.7, na.rm = TRUE) +
    ggplot2::labs(x = "asymmetry (> 0: x leads y)", y = "peak r", colour = colour) +
    ggplot2::theme_minimal()
  if (is.null(colour)) g <- g + ggplot2::scale_colour_manual(values = "black", guide = "none")
  if (length(fcols)) g <- g + ggplot2::facet_wrap(fcols)
  g
}
