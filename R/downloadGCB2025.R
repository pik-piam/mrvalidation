#' @title downloadGCB2025
#' @description Downloads the Global Carbon Budget 2025 global workbook and the national land-use change emissions
#' from the ICOS data portal (licence accepted by cookie).
#' @return Metadata of the downloaded source
#' @author Florian Humpenoeder
#' @seealso \code{\link{readGCB2025}}
#' @examples
#' \dontrun{
#' downloadSource("GCB2025")
#' }
downloadGCB2025 <- function() {
  objects <- c("Global_Carbon_Budget_2025_v1.0.xlsx" = "qSjPBsV1drZnYdH-yCJMmkGn",
               "National_LandUseChange_Carbon_Emissions_2025_v1.0.xlsx" = "milTbWkl0G-MSpdYG3IBIfzy")
  for (file in names(objects)) {
    utils::download.file(paste0("https://data.icos-cp.eu/objects/", objects[[file]]), destfile = file,
                         mode = "wb", method = "libcurl",
                         headers = c(Cookie = paste0("CpLicenseAcceptedFor=", objects[[file]])))
  }
  return(list(url          = "https://doi.org/10.18160/GCP-2025",
              doi          = "10.5194/essd-18-3211-2026",
              title        = "Global Carbon Budget 2025",
              unit         = "GtC per year (global), MtC per year (national)",
              author       = list(person("Pierre", "Friedlingstein"), person("Michael", "O'Sullivan"),
                                  person("Matthew W.", "Jones"), person("Robbie M.", "Andrew")),
              version      = "1.0",
              description  = paste("Land-use change CO2 emissions of the bookkeeping models BLUE, OSCAR and LUCE,",
                                   "global (with the peat drainage and peat fire term) and by country"),
              license      = "Creative Commons Attribution 4.0 License",
              reference    = paste("Friedlingstein, P., O'Sullivan, M., Jones, M. W., Andrew, R. M., et al.:",
                                   "Global Carbon Budget 2025, Earth Syst. Sci. Data, 18, 3211-3288,",
                                   "doi:10.5194/essd-18-3211-2026, 2026.")))
}
