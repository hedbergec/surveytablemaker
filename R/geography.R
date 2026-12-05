#' Group Arizona PUMAs into counties and county groups
#'
#' Looks up the county group of each Arizona PUMA. PUMA boundaries and codes changed with the
#' 2022 ACS file, and the same code can mean a different place: 400 is Coconino County in the
#' 2010 PUMAs (files for 2012 to 2021) and Gila, Graham and Greenlee counties in the 2020 PUMAs.
#' The function picks the boundaries from the survey year.
#'
#' @section Groupings:
#' * `"BigPUMA"`: the county groups of the attainment tables' "Other geographies" section.
#' * `"County"`: the five large counties, with all other groups as "Other Counties".
#' * `"TrendGeo"`: nine areas that can be followed across the change in boundaries. Yuma, La Paz
#'   and Mohave counties are one area. Pima, Pinal and Gila-Graham-Greenlee are near matches,
#'   because a few Pinal census tracts are grouped differently. The other areas match exactly.
#'
#' In the 2020 PUMAs, `"Yuma"` in `"BigPUMA"` and `"County"` is the Yuma City PUMA and not the whole county, and
#' `"Mohave-LaPaz"` is Mohave County alone.
#'
#' @param PUMA PUMA codes.
#' @param YEAR Survey year: one value, or one for each PUMA.
#' @param group The grouping to return.
#' @return A factor. PUMAs that are not in Arizona are missing.
#' @examples
#' az_puma_group(c(400, 400), c(2021, 2024), "BigPUMA")
#' table(az_puma_group(acs_example$PUMA, acs_example$YEAR, "County"))
#' @export
az_puma_group <- function(PUMA, YEAR, group = c("BigPUMA", "County", "TrendGeo")) {
  group <- match.arg(group)
  if (any(YEAR < 2012, na.rm = TRUE)) {
    stop("The crosswalk starts with the 2012 survey year.", call. = FALSE)
  }
  walk <- surveytablemaker::az_puma_crosswalk
  vintage <- ifelse(YEAR >= 2022, 2020, 2010)
  found <- match(paste(vintage, as.integer(PUMA)), paste(walk$puma_vintage, walk$PUMA))
  order <- list(
    County   = c("Maricopa", "Pima", "Pinal", "Yavapai", "Yuma", "Other Counties"),
    BigPUMA  = c("Maricopa", "Pima", "Navajo-Apache", "Coconino", "Yavapai", "Mohave-LaPaz", "Yuma",
                 "Gila-Graham-Greenlee", "Pinal", "Cochise-Santa Cruz", "La Paz-Yuma"),
    TrendGeo = c("Maricopa", "Pima", "Pinal", "Yavapai", "Yuma-La Paz-Mohave", "Coconino",
                 "Navajo-Apache", "Cochise-Santa Cruz", "Gila-Graham-Greenlee")
  )
  factor(walk[[group]][found], order[[group]])
}
