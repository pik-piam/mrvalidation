#' calcValidGS
#'
#' Returns historical FRA 2025 growing stock: reported totals in million m3 (absolute) or m3 per ha (relative).
#' Relative values use the years a country reports, without entries named in mrcommons'
#' growingStockFRAexclusions.csv (copies, no method, not representative, years before a series break) and without
#' planted-forest entries that copy the naturally regenerating value. Where a country gives no natural-forest or
#' plantation value and plantations (planted forest for the natural value) hold under 1 percent of its forest, the
#' whole-forest value stands in for natural forest and forest excluding plantations. A region, and World, gets a value
#' in a year where such countries hold more than half of the category area (\code{\link{toolAggregateCovered}}).
#' The entry rules are those of mrcommons' toolGrowingStockEntries, shared with calcGrowingStockFRA, which fills
#' every year; here only reported values count, the copy test runs over all reporting years, and forest also drops
#' the countries whose naturally regenerating entry is excluded.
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
  "!# @monitor mrvalidation:::toolAggregateCovered"

  # growing stock per ha by FRA category and of forest excluding plantations, in the years a country reports it
  relativeStock <- function(growingStock) {
    smallShare <- 0.01 # planted share of the forest area below which the whole-forest value stands in
    area <- collapseNames(readSource("FRA2025", subtype = "forest_area", convert = TRUE))[, getYears(growingStock), ]
    reported <- collapseNames(readSource("FRA2025", subtype = "growing_stock_reported", convert = TRUE))
    reported <- reported[getItems(growingStock, 1), getYears(growingStock), ] == 1
    areaNames <- c(plantation = "plantationForest", other_planted = "otherPlantedForest",
                   nat_reg = "naturallyRegeneratingForest", planted = "plantedForest", forest = "forestArea")
    natural <- collapseNames(growingStock[, , "gs_ha_nat_reg"])
    natural[!(collapseNames(reported[, , "gs_ha_nat_reg"]) & natural > 0)] <- 0
    forestArea <- collapseNames(area[, , "forestArea"])
    forestStock <- collapseNames(growingStock[, , "gs_ha_forest"])
    forestKnown <- collapseNames(reported[, , "gs_ha_forest"]) & forestStock > 0
    # one series: entries that do not count by the exclusion list (and the copy test, if copyOf is given) are dropped
    countedSeries <- function(stock, known, categoryArea, exclusionCategories, copyOf = NULL) {
      stock[!known] <- 0
      known <- known & toolGrowingStockEntries(stock, exclusionCategories, natural = copyOf) == 1
      stock[!known] <- 0
      return(list(x = stock, weight = categoryArea * known, area = categoryArea))
    }
    series <- list()
    for (category in names(areaNames)) {
      stock <- collapseNames(growingStock[, , paste0("gs_ha_", category)])
      known <- collapseNames(reported[, , paste0("gs_ha_", category)]) & stock > 0
      if (category == "nat_reg") {
        # missing natural value where planted forest holds a small share of the forest: the whole-forest value
        wholeForest <- !known & forestKnown & collapseNames(area[, , "plantedForest"]) < smallShare * forestArea
        wholeForest <- wholeForest & toolGrowingStockEntries(forestStock * forestKnown, "forest") == 1
        stock[wholeForest] <- forestStock[wholeForest]
        known <- known | wholeForest
      }
      exclusionCategories <- if (category == "forest") c("forest", "nat_reg") else category
      copyOf <- if (category %in% c("plantation", "other_planted", "planted")) natural else NULL
      name <- paste0("Resources|Growing Stock|relative|+|", FRAnames(category), " (m3/ha)")
      series[[name]] <- countedSeries(stock, known, collapseNames(area[, , areaNames[[category]]]),
                                      exclusionCategories, copyOf)
    }

    # forest excluding plantations: forest total minus the plantation total where the latter is known; where it is
    # not and plantations hold a small share of the forest, the whole-forest value
    forestTotal <- collapseNames(growingStock[, , "gs_tot_forest"])
    plantTotal <- collapseNames(growingStock[, , "gs_tot_plantation"])
    plantArea <- collapseNames(area[, , "plantationForest"])
    exclArea <- forestArea - plantArea
    exclArea[exclArea < 0] <- 0
    plantReported <- collapseNames(reported[, , "gs_tot_plantation"]) & plantTotal > 0
    known <- collapseNames(reported[, , "gs_tot_forest"]) & forestTotal > 0 & exclArea > 0 &
      (plantReported | plantArea < smallShare * forestArea)
    stock <- (forestTotal - plantTotal) / exclArea
    wholeForest <- !plantReported & forestArea > 0
    stock[wholeForest] <- forestStock[wholeForest]
    known <- known & (plantReported | forestKnown) & stock > 0
    series[["Resources|Growing Stock|relative|Forest excl Plantations (m3/ha)"]] <-
      countedSeries(stock, known, exclArea, exclusionCategories = c("forest", "nat_reg"))
    bind <- function(what) {
      return(mbind(lapply(names(series), function(name) setNames(series[[name]][[what]], name))))
    }
    return(list(x = bind("x"), weight = bind("weight"), area = bind("area")))
  }

  if (datasource == "FRA2025") {
    a <- collapseNames(readSource("FRA2025", subtype = "growing_stock", convert = TRUE))
    # The FRA2025 source labels the primary/introduced growing-stock totals with an inconsistent
    # "gs_total_" prefix (all other categories use "gs_tot_"); normalise it so the category drops
    # and the "gs_tot_" name cleanup below match for every category (otherwise the absolute branch
    # leaks "introduced" and renders garbled names like "GS Total Primary Forest").
    getNames(a) <- gsub("gs_total_", "gs_tot_", getNames(a))
    weight <- referenceArea <- NULL

    if (indicator == "absolute") {
      # drop the "introduced" plantation series and the broken FRA primary-forest series
      # (primary GS ~18 m3/ha area-weighted -> implausible; FRA reports it too sparsely to use)
      absolute <- a[, , grep(pattern = "gs_tot", x = getNames(a), value = TRUE)]
      absolute <- absolute[, , c("gs_tot_introduced", "gs_tot_primary"), invert = TRUE]
      out <- absolute
      getNames(out) <- gsub(pattern = "gs_tot_", replacement = "", x = getNames(out))
      getNames(out) <- FRAnames(getNames(out))
      unit <- "Mm3"
      getNames(out) <- paste0("Resources|Growing Stock|absolute|+|", getNames(out), " (", unit, ")")
    } else if (indicator == "relative") {
      unit <- "m3/ha"
      relative <- relativeStock(a)
      out <- relative$x
      weight <- relative$weight
      referenceArea <- relative$area
    }

    # FRA forest holds no carbon-price afforestation, so it is also the reference for the model's forest without it
    forestName <- grep("|+|Forest (", getNames(out), fixed = TRUE, value = TRUE)
    stopifnot(length(forestName) == 1)
    addCopyAndDims <- function(item) {
      copyName <- sub("|+|Forest (", "|Forest excl CO2-price AR (", forestName, fixed = TRUE)
      item <- mbind(item, setNames(item[, , forestName], copyName))
      return(add_dimension(add_dimension(item, dim = 3.1, add = "scenario", nm = "historical"),
                           dim = 3.2, add = "model", nm = datasource))
    }
  } else {
    stop("No validation data exists for the given datasource!")
  }

  result <- list(x = addCopyAndDims(out),
                 weight = NULL,
                 unit = unit,
                 description = "Growing stock from FAO FRA2025 data")
  if (!is.null(weight)) {
    result$weight <- addCopyAndDims(weight)
    result$aggregationFunction <- toolAggregateCovered
    result$aggregationArguments <- list(area = addCopyAndDims(referenceArea))
    result$description <- "Growing stock per ha from FAO FRA2025, reported values (see calcValidGS)"
  }
  return(result)
}
