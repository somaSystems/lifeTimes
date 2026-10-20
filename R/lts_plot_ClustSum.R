#' lts_leadLagClusterPlot
#'
#'Function to cluster contitions (eg. treatments) and variables (eg. feature measurements) by difference
#'in past vs future lags
#'
#'@importFrom ComplexHeatmap Heatmap
#'@importFrom circlize colorRamp2
#'@importFrom dplyr ungroup %>%
#'@importFrom magrittr %>%
#'@param .removeInstanceOfCategoricalByName regular expression; levels of
#'`.categoryToRemoveInstanceFrom` that match it are removed before clustering
#'(eg. because of perfect correlation, high noise, or artefact)
#'@param .lts_output results of lts_input() function, includes
#'cross correlation calculations and user input variables
#'@param .categoryToRemoveInstanceFrom name of the categorical variable (or
#'"theFeature") to remove levels from
#'@param .lts_chosen_clusterFeature a feature from CCF summary statistics (lts_ccf_summaries) that will be used for heatmap clustering
#'
#'@return a ComplexHeatmap Heatmap object
#'@export
#'

# lts3 <- lts_calc()
#
# librar7
# lts3$lts_CCFcalcs$

lts_plot_ClustSum <- function(
  .lts_output = NULL,
.lts_chosen_clusterFeature = "posNegDiffmedian_corr_by_lag_range",
                                   .removeInstanceOfCategoricalByName = NULL,
                                   .categoryToRemoveInstanceFrom = NULL){




  if(is.null(.lts_output)){
    stop("Enter the output of lts_in().", call. = FALSE)
  }
  subset_sum_join_outputCCFdata <-  .lts_output$lts_CCFcalcs #get ccf calcs (eg ccf and lag), but also get summaries, eg. lead lag diff
  subset_sum_join_outputCCFdata <- .lts_output$lts_ccf_summaries                   #new version


  # lts_final_clusters <-lts3$lts_CCFcalcs #shorten list path to data
  lts_final_clusters <- .lts_output$lts_ccf_summaries$lts_catGroups_summ

  lts_final_clusters

  # sub_lts_final_clusters <- lts_final_clusters[lts_final_clusters$lagRange != "zeroLAG",] #subset to remove zero lag rows

  sub_lts_final_clusters <-lts_final_clusters

  if(!is.null(.removeInstanceOfCategoricalByName)) { #remove levels of a categorical variable whose name matches, then plot as usual
    if (is.null(.categoryToRemoveInstanceFrom) || !.categoryToRemoveInstanceFrom %in% names(sub_lts_final_clusters)) {
      stop("`.categoryToRemoveInstanceFrom` must name one of: ",
           paste(.lts_output$lts_variables$lts_compare_by, collapse = ", "), ".", call. = FALSE)
    }
    keep <- !grepl(.removeInstanceOfCategoricalByName,
                   as.character(sub_lts_final_clusters[[.categoryToRemoveInstanceFrom]]))
    sub_lts_final_clusters <- sub_lts_final_clusters[keep, , drop = FALSE]
  }
  {

    toRemove <-  sub_lts_final_clusters %>%
      dplyr::filter(is.na(!!rlang::sym(.lts_chosen_clusterFeature))) # NB: to remove NA could remove this step


    if(nrow(toRemove)>0){
      message("Removing ", nrow(toRemove), " group row(s) where `", .lts_chosen_clusterFeature, "` is NA.")
    }

    rmna_subset_meanLagRange_join_outputCCFdata <-  sub_lts_final_clusters %>%
      dplyr::filter(!is.na(!!rlang::sym(.lts_chosen_clusterFeature))) # NB: could remove this step

    filt_rmna_subset_meanLagRange_join_outputCCFdata<- rmna_subset_meanLagRange_join_outputCCFdata %>%
      dplyr::ungroup()%>%
      dplyr::select(.lts_output$lts_variables$lts_compare_by,!!rlang::sym(.lts_chosen_clusterFeature))

    unq_filt_rmna_subset_meanLagRange_join_outputCCFdata <- unique(filt_rmna_subset_meanLagRange_join_outputCCFdata) #filtering before make matrix

    wide_unq_filt_rmna_subset_meanLagRange_join_outputCCFdata <- tidyr::pivot_wider(
      unq_filt_rmna_subset_meanLagRange_join_outputCCFdata,
      names_from = .lts_output$lts_variables$lts_compare_by[1],
      values_from = !!rlang::sym(.lts_chosen_clusterFeature))
    mw_prePost <- as.matrix(wide_unq_filt_rmna_subset_meanLagRange_join_outputCCFdata[-1])
    rownames(mw_prePost) <- wide_unq_filt_rmna_subset_meanLagRange_join_outputCCFdata[[1]]

    hasNA_So_removedFromMatrix <- names(which(rowSums(is.na(mw_prePost)) > 0))
    if(length(hasNA_So_removedFromMatrix)>0){  #conditional added March 11 2022
    message("Removed from the heatmap because of NA: ", paste(hasNA_So_removedFromMatrix, collapse = ", "))}

    narm_mw_prePost <- stats::na.omit(mw_prePost)

    col_fun = circlize::colorRamp2(c(min(narm_mw_prePost), 0,max(narm_mw_prePost)), c("steelblue4", "white", "gold"))

    return(ComplexHeatmap::Heatmap(narm_mw_prePost, col = col_fun))
  }
}



