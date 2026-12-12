#' @title downloadGCB2026
#' @description Downloads the land-use change CO2 emissions (ELUC) of the Global Carbon Budget 2026 from Zenodo:
#' the global file and the country-level files of net emissions, clearing for permanent land use, conversion among
#' cropland, pasture and urban land, and peat.
#' @return Metadata of the downloaded source
#' @author Florian Humpenoeder
#' @seealso \code{\link{readGCB2026}}
#' @examples
#' \dontrun{
#' downloadSource("GCB2026")
#' }
downloadGCB2026 <- function() {
  files <- c("GCB2026_ELUC_global_1850-2025.xlsx",
             paste0("GCB2026_ELUC_country-level_",
                    c("01-net-eluc", "05-cropland-pasture-urban", "06-peat-emissions",
                      "07-clearing-forest-permanent", "09-clearing-nonforest-permanent"),
                    "_1850-2025.xlsx"))
  for (file in files) {
    utils::download.file(paste0("https://zenodo.org/records/23528902/files/", file, "?download=1"),
                         destfile = file, mode = "wb")
  }
  return(list(url          = "https://doi.org/10.5281/zenodo.23528902",
              doi          = "10.5281/zenodo.23528902",
              title        = "Land-use change CO2 emissions (ELUC) data for the Global Carbon Budget 2026",
              unit         = "PgC per year (global), TgC per year (country)",
              author       = list(person("Clemens", "Schwingshackl"), person("Thomas", "Gasser"),
                                  person("Zhangcai", "Qin"), person("Gereon", "Seeberg"), person("Ziwang", "Fu"),
                                  person("Julia", "Pongratz")),
              version      = "1.0",
              description  = paste("Net land-use change CO2 emissions, clearing for permanent land use, conversion",
                                   "among cropland, pasture and urban land, and peat drainage and peat fire emissions",
                                   "of the bookkeeping models BLUE, OSCAR and LUCE, global and by country"),
              license      = "Creative Commons Attribution 4.0 International",
              reference    = paste("Schwingshackl, C., Gasser, T., Qin, Z., Seeberg, G., Fu, Z., Pongratz, J.:",
                                   "Land-use change CO2 emissions (ELUC) data for the Global Carbon Budget 2026,",
                                   "Zenodo, doi:10.5281/zenodo.23528902, 2026.")))
}
