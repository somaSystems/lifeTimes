#' lts_pairs
#' This function takes a vector of column names as strings, and creates input to the ".lts_comparisons" argument of "lts_input". It takes a list of all the columns you are interested in and generates all possible non redundant, non self pairs.
#'
#' Alternatively, by setting "defined = TRUE", this function can take a table of pre-defined variables to compare.
#' @param cols a vector of column names to be compared
#' @param defined set to TRUE if entering a table or dataframe of pre-defined pairs:
#'   the first column is y and the second x, unless the columns are named `y` and `x`
#' @return returns a list of elements, where each element is a list of variables that will have CCFs calculated.
#'   Each pair is named `list(y = <first column>, x = <second column>)`. A CCF
#'   peak at a positive lag means `x` leads `y` (see `lts_input()`).
#' @export
#'
#' @examples  lts_pairsMaker(c("pigeon","ferret","crab"))
#'

lts_pairsMaker <- function(cols = NULL,
                           defined = FALSE){

  if(defined == TRUE){
    df_lts_pairs <- as.data.frame(cols, stringsAsFactors = FALSE)
    if (setequal(names(df_lts_pairs), c("x", "y"))) df_lts_pairs <- df_lts_pairs[c("y", "x")] #columns named y and x are matched by name
    } else{


  # compareColsNames <- colnames(cols) #TODO, take colnums from dataframe and get names
  # lts_pairs  <- gtools::combinations(n = length(cols), #make unique and non self pairings of columns
  #                                    r =2, v = cols)

  expand.grid.unique <- function(x, y, include.equals=FALSE) # courtesy https://stackoverflow.com/users/2138016/ferdinand-kraft
  {
    x <- unique(x)

    y <- unique(y)

    g <- function(i)
    {
      z <- setdiff(y, x[seq_len(i-include.equals)])

      if(length(z)) cbind(x[i], z, deparse.level=0)
    }

    lts_pairs <- do.call(rbind, lapply(seq_along(x), g))
    return(lts_pairs)
  }

  lts_pairs <- expand.grid.unique(cols, cols)

  df_lts_pairs <- as.data.frame(lts_pairs)} #make sets of pairs a dataframe

  paired <- mapply(c, as.character(df_lts_pairs[[1]]), as.character(df_lts_pairs[[2]]), SIMPLIFY = FALSE) #make a list of sets of pairs (factors become names)

  lts_listOflists <- lapply(paired, function(x) stats::setNames(as.list(x), c("y", "x"))) #create lists of pairs, first = y, second = x

  return(lts_listOflists)

}
