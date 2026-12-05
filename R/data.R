#' Made-up American Community Survey data
#'
#' Simulated person records in the layout of the ACS 1-year PUMS person file, for six states and two years, for
#' examples and practice. **Every value is made up.** The values came from a random number generator with invented
#' probabilities, and no survey record was used. Estimates from these data say nothing about any place.
#'
#' Only the variable names and codes are those of the real file, so code written for the example works on
#' the real data. Every code of the real file is used, including the codes for missing values, so
#' recodes have to handle them as they would with real data.
#'
#' @section Variables:
#' Codes are from the 2024 ACS PUMS Data Dictionary. `NA` is a blank in the real file.
#' * `SERIALNO`, `SPORDER`: Record ID and person number
#' * `YEAR`: Survey year, 2023 or 2024. Each year is a separate sample, with its own replicate weights
#' * `STATE`, `PUMA`: State FIPS code (4, 6, 8, 32, 35 or 49) and PUMA code (made up)
#' * `AGEP`, `SEX`: Age; sex (1 male, 2 female)
#' * `HISP`: Hispanic origin. 1 not Hispanic; 2 Mexican, 3 Puerto Rican, 4 Cuban, 5 Dominican, 6 to 12 Central
#'   American, 13 to 22 South American, 23 Spaniard, 24 all other Hispanic origins
#' * `RAC1P`: Race. 1 White alone, 2 Black alone, 3 American Indian alone, 4 Alaska Native alone, 5 American
#'   Indian and Alaska Native tribes specified, 6 Asian alone, 7 Native Hawaiian and Other Pacific Islander
#'   alone, 8 Some Other Race alone, 9 Two or More Races. Hispanic people can be of any race
#' * `SCHL`: Educational attainment. 1 to 15 no high school diploma (15 is 12th grade, no diploma), 16
#'   regular diploma, 17 GED, 18 and 19 some college, 20 associate's, 21 bachelor's, 22 master's, 23
#'   professional, 24 doctorate; `NA` under age 3
#' * `SCH`: School enrollment. 1 not enrolled, 2 public school or college, 3 private school, college or
#'   home school; `NA` under age 3
#' * `ESR`: Employment status. 1 and 2 civilian employed, 3 unemployed, 4 and 5 armed forces, 6 not in labor
#'   force; `NA` under age 16
#' * `LANX`: Speaks a language other than English at home (1 yes, 2 no, `NA` under age 5)
#' * `ENG`: Ability to speak English (1 very well, 2 well, 3 not well, 4 not at all). `NA` for people who
#'   speak only English and for children under 5
#' * `POVPIP`: Income-to-poverty ratio in percent (501 is 501 percent or more); `NA` when poverty status is
#'   not determined, such as in group quarters
#' * `PINCP`: Personal income; `NA` under age 15
#' * `DIS`: Disability recode (1 with a disability, 2 without). 1 when any of the six questions is yes
#' * `DDRS`, `DEAR`, `DEYE`, `DOUT`, `DPHY`, `DREM`: Six disability questions (1 yes, 2 no), each asked from
#'   a different age
#' * `PWGTP`, `PWGTP1` to `PWGTP80`: Person weight and 80 replicate weights. See [design_acs()]
#'
#' @format A data frame with 6,000 rows and 104 variables.
#' @source Simulated. See `data-raw/make_data.R` in the source package.
"acs_example"

#' Made-up Current Population Survey data
#'
#' Simulated person-month records in the layout of an IPUMS-CPS extract of the basic monthly files for six states
#' and one year. **Every value is made up**, in the same way as [acs_example].
#'
#' A household is interviewed for 4 months, rests for 8 and returns for 4, so in one calendar year a household and
#' its members are in up to 4 monthly files. `CPSID` identifies the household across months. Codes are from the
#' codebook that IPUMS provides with each extract, and the detailed codes are used, so recodes have to handle them as
#' they would with real data. Check the documentation of your own extract for its weights and sample design.
#'
#' @format A data frame with 3,260 rows:
#' \describe{
#'   \item{YEAR, MONTH}{Survey year and month}
#'   \item{CPSID, PERNUM}{Household ID, the same in every month the household is interviewed; person number in the
#'     household}
#'   \item{STATEFIP, COUNTY}{State FIPS code; county FIPS code, or 0 when the county is not identified}
#'   \item{WTFINL}{Basic monthly weight}
#'   \item{AGE, SEX}{Age; sex (1 male, 2 female)}
#'   \item{RACE}{Race. 100 White, 200 Black, 300 American Indian/Aleut/Eskimo, 651 Asian only, 652
#'     Hawaiian/Pacific Islander only, 801 to 830 two or more races (801 White-Black, 802 White-American
#'     Indian, 803 White-Asian, and so on)}
#'   \item{HISPAN}{Hispanic origin. 0 not Hispanic; 100 to 109 Mexican origins, 200 Puerto Rican, 300 Cuban,
#'     400 Dominican, 500 Salvadoran, 600 to 612 other Hispanic origins; 901 and 902 unknown}
#'   \item{EDUC}{Educational attainment. 2 to 71 no high school diploma (71 is 12th grade, no diploma), 73
#'     high school diploma or equivalent, 81 some college, 91 and 92 associate's, 111 bachelor's, 123
#'     master's, 124 professional, 125 doctorate}
#'   \item{PROFCERT, STATECERT}{Has an active professional certification or license; has one issued by a government
#'     (1 no, 2 yes, 99 not in universe: STATECERT is 99 for people without a certification)}
#'   \item{DIFFANY}{Any difficulty (1 no, 2 yes)}
#' }
#' @source Simulated. See `data-raw/make_data.R` in the source package.
"cps_example"
