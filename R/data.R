#' Made-up American Community Survey data
#'
#' Simulated person records in the layout of the 2024 ACS 1-year PUMS person file for Arizona, for
#' examples and practice. **Every value is made up.** The values came from a random number
#' generator with invented probabilities, and no survey record was used. Estimates from these
#' data say nothing about Arizona.
#'
#' Only the variable names and codes are those of the real file, so code written for the example works on
#' the real data.
#'
#' @section Variables:
#' * `SERIALNO`, `SPORDER`: Record ID and person number
#' * `YEAR`, `STATE`, `PUMA`: Survey year, state FIPS code and 2020 PUMA code
#' * `AGEP`, `SEX`: Age; sex (1 male, 2 female)
#' * `RAC1P`, `HISP`: Race; Hispanic origin (1 not Hispanic)
#' * `SCHL`, `SCH`: Educational attainment (20 associate's, 21 bachelor's, 22 to 24 graduate); school enrollment (1 not enrolled, 2 public, 3 private)
#' * `ESR`: Employment status (1 employed, 3 unemployed, 6 not in labor force)
#' * `ENG`: Ability to speak English (1 very well to 4 not at all). Missing for people who speak only English
#' * `POVPIP`, `PINCP`: Income-to-poverty ratio (501 is 501 percent or more); personal income
#' * `DDRS`, `DEAR`, `DEYE`, `DOUT`, `DPHY`, `DREM`: Six disability questions (1 yes, 2 no)
#' * `PWGTP`, `PWGTP1` to `PWGTP80`: Person weight and 80 replicate weights
#'
#' @format A data frame with 3,000 rows and 102 variables.
#' @source Simulated. See `data-raw/make_data.R` in the source package.
"acs_example"

#' Made-up Current Population Survey data
#'
#' Simulated person-month records in the layout of an IPUMS-CPS extract of the 2024 basic monthly files for
#' Arizona. **Every value is made up**, in the same way as [acs_example].
#'
#' @format A data frame with 3,000 rows, 250 for each month:
#' \describe{
#'   \item{YEAR, MONTH, STATEFIP}{Survey year and month; state FIPS code}
#'   \item{COUNTY}{County FIPS code, or 0 when the county is not identified}
#'   \item{WTFINL}{Basic monthly weight}
#'   \item{AGE, SEX, RACE, HISPAN}{Age, sex, race and Hispanic origin}
#'   \item{EDUC}{Educational attainment (91 and 92 associate's, 111 and above bachelor's or higher)}
#'   \item{PROFCERT, STATECERT}{Has an active professional certification or license; has one issued by a government
#'     (1 no, 2 yes, 99 not asked)}
#'   \item{DIFFANY}{Any difficulty (1 no, 2 yes)}
#' }
#' @source Simulated. See `data-raw/make_data.R` in the source package.
"cps_example"

#' County groups of Arizona PUMAs
#'
#' One row for each Arizona Public Use Microdata Area in the 2010 boundaries (ACS files for 2012
#' to 2021) and the 2020 boundaries (files for 2022 and later). [az_puma_group()] uses this table.
#'
#' @format A data frame with columns `puma_vintage`, `PUMA`, `BigPUMA`, `County` and `TrendGeo`.
#' @source Made from the Census Bureau's 2010 and 2020 tract-to-PUMA relationship files.
"az_puma_crosswalk"

#' Parameters of the CPS generalized variance function
#'
#' Parameters and factors for approximate standard errors of CPS basic monthly estimates, from
#' the "Employed" rows of the BLS tables. BLS says they can be used for estimates back to 2003.
#'
#' @format A data frame with one row per group:
#' \describe{
#'   \item{group, also}{Label of the group, and other labels that mean the same, separated by `|`}
#'   \item{table, row}{Where the values are in the BLS workbook}
#'   \item{alpha, beta}{Parameters}
#'   \item{f_quarterly, f_yearly}{Factors for quarterly and yearly averages}
#' }
#' @source Bureau of Labor Statistics, *Parameters and factors for calculating standard errors*, tables PF-1, PF-2, PF-3
#'   and PF-6, models updated with October 2023 data,
#'   <https://www.bls.gov/cps/methods/parameters-and-factors-for-calculating-standard-errors.xlsx>.
"cps_gvf"

#' Population totals for the CPS generalized variance function
#'
#' Civilian noninstitutional population 16 years and over in the United States, annual averages.
#' The 2025 value is an 11-month average, because there was no survey in October 2025.
#'
#' To use a year that is not here, add it:
#' `design_cps_gvf(npop = rbind(cps_npop, data.frame(year = 2026, npop = ...)))`.
#'
#' @format A data frame with columns `year` and `npop`.
#' @source Bureau of Labor Statistics, series LNU00000000.
"cps_npop"

#' Column positions of two IPUMS-CPS extracts
#'
#' The layouts of the extracts used for the Arizona attainment tables. [read_cps_ipums()] uses one of them when
#' the records of a file have the same length and no other layout is given.
#'
#' @format A data frame with columns `extract`, `width` (characters per record), `name`,
#'   `start`, `end` and `decimals` (implied decimal places).
#' @source Codebooks that IPUMS CPS provides with each extract, <https://cps.ipums.org>.
"cps_layouts"
