#' lts_join_metadata_to_ccf
#' @importFrom magrittr "%>%"
#' @importFrom magrittr %>%
#' @param .lts_variables user description of variables taken from "lts_input()", otherwise taken from built in default set of variables.
#' @param .lts_dfccf output from lts_ccf_to_df
#' @return a list that includes time series data, and strings from user input that map variables in the time series data to input in lifeTimes functions. Eg. which column of dataframe is the unit of "time", which is the categorical variables, and which are the variables to compare when generating CCFs.
#'

lts_metaData_ccf_join <- function(
  .lts_dfccf = ccf_df,
  .lts_variables = lts ){


  if(is.null(.lts_variables)){
    .lts_variables <- lts_defaultVariables
  }

  unq_compareBy <- unique(.lts_variables$lts_data[, c(.lts_variables$lts_compare_by, .lts_variables$lts_uniqueID_colname)]) #categorical variables

  lts_ccfWith_compareBy <- dplyr::left_join(.lts_dfccf, unq_compareBy, by = c(.lts_variables$lts_uniqueID_colname )) #join categoricals


  if(!is.null(.lts_variables$lts_metaData)){
    unq_metaData <- unique(.lts_variables$lts_data[, c(.lts_variables$lts_metaData, .lts_variables$lts_uniqueID_colname)])  #uses metaData
    lts_ccfWithMetaData_compareBy <- dplyr::left_join(lts_ccfWith_compareBy, unq_metaData, by = .lts_variables$lts_uniqueID_colname)
  } else
  { lts_ccfWithMetaData_compareBy <- lts_ccfWith_compareBy
  }

  #remove CCF values that are NA (e.g. one series is constant, or there are
  #no overlapping observations at that lag), and say which unit x pair they came from
  na_ccf <- is.na(lts_ccfWithMetaData_compareBy$theCCF)
  if(any(na_ccf)){
    na_rows_key_feat <- unique(lts_ccfWithMetaData_compareBy[na_ccf, c(.lts_variables$lts_uniqueID_colname, "theFeature")])
    na_labels <- paste0(na_rows_key_feat[[.lts_variables$lts_uniqueID_colname]], " (",
                        gsub(" \n versus \n ", " vs ", as.character(na_rows_key_feat$theFeature), fixed = TRUE), ")")
    message("CCF values are NA and were removed for ", length(na_labels), " unit x pair(s): ",
            paste(utils::head(na_labels, 10), collapse = ", "), if (length(na_labels) > 10) ", ..." else "")
    lts_ccfWithMetaData_compareBy <- lts_ccfWithMetaData_compareBy[!na_ccf, , drop = FALSE]
    rownames(lts_ccfWithMetaData_compareBy) <- NULL
  }




  return(lts_ccfWithMetaData_compareBy)
}
