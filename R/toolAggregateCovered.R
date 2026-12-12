#' @title toolAggregateCovered
#' @description Weighted mean of country values as in \code{\link[madrat]{toolAggregate}}, set to NA in a year in
#' which the countries of a region with a value (weight above 0) hold no more than \code{threshold} of the region's
#' reference area.
#' @param x country values
#' @param rel mapping, as in \code{\link[madrat]{toolAggregate}}
#' @param weight weight per country and year, 0 for countries without a value
#' @param to aggregation target, as in \code{\link[madrat]{toolAggregate}}
#' @param area reference area per country and year, same dimensions as weight
#' @param threshold share of the reference area that countries with a value must exceed
#' @param ... further arguments passed by madrat (ignored)
#' @return magpie object with the aggregated values
#' @author Florian Humpenoeder
#' @seealso \code{\link{calcValidGS}}
toolAggregateCovered <- function(x, rel, weight, to = NULL, area, threshold = 0.5, ...) {
  out <- toolAggregate(x, rel, weight = weight, from = "country", to = to, zeroWeight = "setNA")
  covered <- toolAggregate(weight, rel, from = "country", to = to)
  coverage <- covered / toolAggregate(area, rel, from = "country", to = to)
  coverage[is.na(coverage)] <- 0
  out[coverage <= threshold] <- NA
  return(out)
}
