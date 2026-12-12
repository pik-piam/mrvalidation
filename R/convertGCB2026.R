#' @title convertGCB2026
#' @description Fills missing countries of the country-level Global Carbon Budget 2026 data with 0.
#' @param x magpie object from \code{\link{readGCB2026}}
#' @param subtype "national"; the global data have no country dimension (read with \code{convert = FALSE})
#' @return magpie object on ISO country level
#' @author Florian Humpenoeder
#' @seealso \code{\link{readGCB2026}}
convertGCB2026 <- function(x, subtype = "global") {
  if (subtype != "national") {
    stop("only the national data can be converted, read the global data with convert = FALSE")
  }
  x <- toolConditionalReplace(x, "is.na()", 0)
  return(toolCountryFill(x, fill = 0))
}
