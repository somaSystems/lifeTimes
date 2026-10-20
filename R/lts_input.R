#' lts_input
#'
#' @importFrom magrittr "%>%"
#' @importFrom magrittr %>%
#' @param .tsData tidy time series data
#' @param .time name of the "time" variable
#' @param .compare_categorical names of categorical or explanatory variables to compare CCFs by. In future releases of this function, if there is only one explanatory variable, it will be possible to include a key of set of ".pairedComparisons".
#' @param .pairedComparisons a list of pairs of variable names to generate cross
#'   correlations for. Each pair is either named, `list(y = "a", x = "b")`, or
#'   unnamed, `list("a", "b")`, in which case the first element is `y` and the
#'   second is `x`. Lag sign: the CCF at lag k estimates
#'   cor(y[t + k], x[t]), so a peak at a positive lag means `x` leads `y`.
#' @param .plot_measured_variables logical parameter, set to TRUE if using one categorical variables and want different CCFs plotted against a single categorical variable.
#' @param .uniqueID_colname name of column with a unique identifier for each unit
#'   (e.g. cell or track). IDs must be unique across the whole dataset, not just
#'   within a category: if track IDs restart per condition, paste the condition
#'   into the ID.
#' @param .lagMax maximum lag in CCFs, in time steps. If NULL, the
#'   `stats::ccf()` default for the median number of observations per unit is
#'   used for all units.
#' @param .timeStep sampling interval, in the units of `as.numeric(time)` (days
#'   for Date, seconds for POSIXct). If NULL it is inferred from the data; see
#'   `lts_time_grid()`. CCF lags are counted in these steps.
#' @param .clusterByPortions defaults to cluster by mean correlation at mode maximum correlated lag, otherwise clusters by "portion" that each grouping/facet of data represents as a total of category 1.
#' @param .metaData name of columns with metaData
#'
#' @return a list that includes time series data, and strings from user input that map variables in the time series data to input in lifeTimes functions. Eg. which column of dataframe is the unit of "time", which is the categorical variables, and which are the variables to compare when generating CCFs.
#' @export




lts_input <-  function(.tsData = NULL,
                       .time = c("dayOfseason"),
                       .compare_categorical = c("season","catchmentRegion"), #Categorical variables (defaults match lts_in())
                       .plot_measured_variables = FALSE,
                       .pairedComparisons =  list(
                         pair_1 = list(y = "flow_m3s", x = "rainfall_cm")), #pairedVarCCF
                       .uniqueID_colname = "key_num",
                       .lagMax = NULL, #hotfix july 27 2022
                       .clusterByPortions = FALSE, #hotfix August 2 2022
                       .metaData = NULL,
                       .timeStep = NULL) {

# lts_input <-  function(.tsData = NULL,
#                        .time = c("dayOfseason"),
#                        .compare_categorical = c("season","catchmentRegion"), #Categorical variables
#                        .plot_measured_variables = FALSE,
#                        .pairedComparisons = list(
#                          pair_1 =list(x ="flow_m3s" , y ="rainfall_cm" )), #pairedVarCCF
#                        .uniqueID_colname = "key_num",
#                        .metaData = NULL) {

  if(is.null(.tsData)){.tsData <- lts_catchmentsAndRivers}

  .tsData <- as.data.frame(.tsData) #could remove this?

  #stop early with an informative error, before anything is coerced or computed
  lts_validate_input(list(lts_data = .tsData,
                          lts_time = .time,
                          lts_compare_by = .compare_categorical,
                          lts_plot_measured_variables = .plot_measured_variables,
                          lts_pariedComparisons = .pairedComparisons,
                          lts_uniqueID_colname = .uniqueID_colname,
                          lts_metaData = .metaData,
                          lts_timeStep = .timeStep))

  .tsData[.compare_categorical ] <- lapply(   .tsData[.compare_categorical ] , as.factor) #make compare_by variables, as factors
  .tsData[.uniqueID_colname ] <- lapply(   .tsData[.uniqueID_colname ] , as.character) #make uniqueID_colname as character #hotxfix feb 20 2022, because uniqueID as numeric cause problems in summaries function


  lts_variables <- list(lts_data = .tsData, #create list of variables
                        lts_time = .time,
                        lts_compare_by = .compare_categorical,
                        lts_plot_measured_variables = .plot_measured_variables,
                        lts_pariedComparisons = .pairedComparisons,
                        lts_uniqueID_colname = .uniqueID_colname,
                        lts_lagMax = .lagMax, # hotfix july 27 2-22
                        lts_clusterByPortions = .clusterByPortions, #hotfix August 2 2022
                        lts_metaData = .metaData,
                        lts_timeStep = .timeStep)

  lts_variables$lts_pariedComparisons <- lts_normalise_pairs(.pairedComparisons) #canonical (y, x) order

  lts_inputVars <-lts_variables

  # lts_tsToWide(lts_inputVars) %>%
  #   lts_wide_ts_to_ccf(.lts_variables = lts_inputVars) %>%
  #   lts_ccf_df(.lts_variables = lts_inputVars) %>%
  #   lts_metaData_ccf_join(.lts_variables = lts_inputVars) %>%
  #   lts_clusterCCFs(.lts_variables = lts_inputVars) %>%
  #   lts_leadLagCorr_diffs(.lts_variables = lts_inputVars) -> lts_Output

  return(lts_inputVars)

}
