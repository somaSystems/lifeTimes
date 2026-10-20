#' Put variable pairs into canonical (y, x) order
#'
#' Internal. A pair may be given unnamed, `list("a", "b")`, meaning y = "a" and
#' x = "b", or named, `list(y = "a", x = "b")` or `list(x = "b", y = "a")`.
#' Named pairs are matched by name, so element order no longer matters.
#'
#' The CCF for a pair is `stats::ccf(y, x)`, which at lag k estimates
#' cor(y[t + k], x[t]). A peak at a positive lag therefore means x leads y.
#'
#' @param .pairs list of pairs
#' @return list of pairs, each `list(y = <chr>, x = <chr>)`, with outer names kept
#' @keywords internal
#' @noRd
lts_normalise_pairs <- function(.pairs) {
  out <- lapply(.pairs, function(p) {
    nm <- names(p)
    if (!is.null(nm) && setequal(nm, c("x", "y"))) {
      list(y = p[["y"]], x = p[["x"]])
    } else {
      list(y = p[[1]], x = p[[2]])
    }
  })
  names(out) <- names(.pairs)
  out
}
