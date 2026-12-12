#' @title convertGCB2025
#' @description Fills missing countries of the national Global Carbon Budget 2025 data with 0.
#' @param x magpie object from \code{\link{readGCB2025}}
#' @param subtype "national"; the global data have no country dimension (read with \code{convert = FALSE})
#' @return magpie object on ISO country level
#' @author Florian Humpenoeder
#' @seealso \code{\link{readGCB2025}}
convertGCB2025 <- function(x, subtype = "global") {
  if (subtype != "national") {
    stop("only the national data can be converted, read the global data with convert = FALSE")
  }
  x <- toolConditionalReplace(x, "is.na()", 0)
  return(toolCountryFill(x, fill = 0))
}
