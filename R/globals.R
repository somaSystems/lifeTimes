# Column names used with non-standard evaluation (dplyr/ggplot2). Declared so
# that R CMD check does not report "no visible binding for global variable".
utils::globalVariables(c(
  "theCCF", "theLAG", "theFeature", "lag_range", "LAGatMaxCCF", "maxCCF",
  "allDataModeLag", "catGroups_ModeLAGatMax", "catGroups_mean_corr_atModeLAG",
  "posNegDiffmedian_corr_by_lag_range", "melted_var", "melted_measures",
  "allDataModeLag_ties", "catGroups_ModeLAG_ties", "catGroups_mean_maxCCF", "mean_maxCCF",
  "x", "y", "xend", "yend", "where"
))

#' @importFrom stats IQR median sd var na.pass dist hclust prcomp
#' @noRd
NULL
