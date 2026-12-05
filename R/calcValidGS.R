#' calcValidGS
#'
#' Returns historical FRA 2025 growing stock: reported totals in million m3 (absolute) or m3 per ha (relative,
#' gap-filled as the MAgPIE calibration targets, see mrcommons calcGrowingStockFRA)
#'
#' @param datasource "FRA2025"
#' @param indicator type of indicator (relative or absolute)
#' @return List of magpie object with growing stock
#' @author Abhijeet Mishra
#' @import magpiesets
#' @importFrom magclass getNames
#' @importFrom magpiesets FRAnames
#'
calcValidGS <- function(datasource = "FRA2025", indicator = "relative") {

  if (datasource == "FRA2025") {
    a <- collapseNames(readSource("FRA2025", subtype = "growing_stock", convert = TRUE))
    # The FRA2025 source labels the primary/introduced growing-stock totals with an inconsistent
    # "gs_total_" prefix (all other categories use "gs_tot_"); normalise it so the category drops
    # and the "gs_tot_" name cleanup below match for every category (otherwise the absolute branch
    # leaks "introduced" and renders garbled names like "GS Total Primary Forest").
    getNames(a) <- gsub("gs_total_", "gs_tot_", getNames(a))
    indicatorname  <- "Resources|Growing Stock|"

    if (indicator == "absolute") {
      # drop the "introduced" plantation series and the broken FRA primary-forest series
      # (primary GS ~18 m3/ha area-weighted -> implausible; FRA reports it too sparsely to use)
      absolute <- a[, , grep(pattern = "gs_tot", x = getNames(a), value = TRUE)]
      absolute <- absolute[, , c("gs_tot_introduced", "gs_tot_primary"), invert = TRUE]
      indicatorname <- paste0(indicatorname, indicator, "|+|")
      out <- absolute
      getNames(out) <- gsub(pattern = "gs_tot_", replacement = "", x = getNames(out))
      getNames(out) <- FRAnames(getNames(out))
      unit <- "Mm3"
      weight <- NULL
    } else if (indicator == "relative") {
      # drop the "introduced" plantation series and the broken FRA primary-forest series (see above)
      relative <- a[, , grep(pattern = "gs_ha", x = getNames(a), value = TRUE)]
      relative <- relative[, , c("gs_ha_introduced", "gs_ha_primary"), invert = TRUE]
      indicatorname <- paste0(indicatorname, indicator, "|+|")
      out <- relative
      getNames(out) <- gsub(pattern = "gs_ha_", replacement = "", x = getNames(out))
      getNames(out) <- FRAnames(getNames(out))
      # same convention as the MAgPIE calibration targets: countries
      # without a stock entry are filled, countries without any value get no weight
      for (category in c("plantation", "other_planted", "nat_reg", "planted", "forest")) {
        filled <- calcOutput("GrowingStockFRA", category = category, indicator = "per_ha", aggregate = FALSE)
        out[, , FRAnames(category)] <- filled[getItems(out, 1), getYears(out), ]
      }
      unit <- "m3/ha"
      weight <- collapseNames(readSource("FRA2025", subtype = "forest_area", convert = TRUE))
      getNames(weight) <- FRAnames(getNames(weight))
      weight <- weight[, , getNames(out)]
      weight[out == 0] <- 0
      # no stock where FRA reports no area of the category (e.g. JPN plantations)
      out[weight == 0] <- 0
      getNames(weight) <- paste0(indicatorname, getNames(weight), " (", unit, ")")
      weight <- weight + 10^(-10)
    }

    getNames(out) <- paste0(indicatorname, getNames(out), " (", unit, ")")
    # FRA forest holds no carbon-price afforestation, so it is also the reference for the model's forest without it
    forestName <- grep("|+|Forest (", getNames(out), fixed = TRUE, value = TRUE)
    if (length(forestName) == 1) {
      exclName <- sub("|+|Forest (", "|Forest excl CO2-price AR (", forestName, fixed = TRUE)
      out <- mbind(out, setNames(out[, , forestName], exclName))
      if (!is.null(weight)) {
        weight <- mbind(weight, setNames(weight[, , forestName], exclName))
      }
    }

    out <- add_dimension(out, dim = 3.1, add = "scenario", nm = "historical")
    out <- add_dimension(out, dim = 3.2, add = "model", nm = datasource)
  } else {
    stop("No validation data exists for the given datasource!")
  }

  return(list(x = out,
              weight = weight,
              unit = unit,
              description = "Growing stock from FAO FRA2025 data"))
}
