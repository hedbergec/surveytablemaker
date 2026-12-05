# Builds the data sets in data/. Run from the package root: Rscript data-raw/make_data.R

# ---- Public reference data ------------------------------------------------------------------

# Groups of Arizona PUMAs, made from the Census tract-to-PUMA files for 2010 and 2020:
# https://www2.census.gov/geo/docs/maps-data/data/rel/2010_Census_Tract_to_2010_PUMA.txt
# https://www2.census.gov/geo/docs/maps-data/data/rel2020/2020_Census_Tract_to_2020_PUMA.txt
az_puma_crosswalk <- read.csv("data-raw/az_puma_crosswalk.csv")

# Parameters and factors from the "Employed" rows of the BLS PF tables (models updated with October 2023 data):
# https://www.bls.gov/cps/methods/parameters-and-factors-for-calculating-standard-errors.xlsx
cps_gvf <- read.csv("data-raw/cps_gvf.csv", strip.white = TRUE)

# Civilian noninstitutional population 16 and over, annual averages. BLS series LNU00000000.
# 2025 is an 11-month average: there was no survey in October 2025.
cps_npop <- data.frame(
  year = 2019:2025,
  npop = c(259175, 260329, 261445, 263973, 266942, 268571, 273653) * 1000
)

# Column positions of the two IPUMS-CPS extracts used for the Arizona attainment tables
vars <- c("YEAR", "SERIAL", "MONTH", "HWTFINL", "CPSID", "ASECFLAG", "ASECWTH", "STATEFIP", "COUNTY",
          "PERNUM", "WTFINL", "CPSIDP", "CPSIDV", "ASECWT", "AGE", "RACE", "HISPAN", "PROFCERT",
          "STATECERT", "JOBCERT", "EDUC", "DIFFANY")
new <- data.frame(
  extract = "2019, 2021-2025", width = 128, name = vars,
  start = c(1, 5, 10, 12, 22, 36, 37, 48, 50, 55, 57, 71, 85, 100, 111, 113, 116, 119, 121, 123, 125, 128),
  end   = c(4, 9, 11, 21, 35, 36, 47, 49, 54, 56, 70, 84, 99, 110, 112, 115, 118, 120, 122, 124, 127, 128)
)
old <- data.frame(
  extract = "2024", width = 106, name = setdiff(vars, c("ASECWTH", "ASECWT")),
  start = c(1, 5, 10, 12, 22, 36, 37, 39, 44, 46, 60, 74, 89, 91, 94, 97, 99, 101, 103, 106),
  end   = c(4, 9, 11, 21, 35, 36, 38, 43, 45, 59, 73, 88, 90, 93, 96, 98, 100, 102, 105, 106)
)
cps_layouts <- rbind(new, old)
cps_layouts$decimals <- ifelse(cps_layouts$name %in% c("HWTFINL", "ASECWTH", "WTFINL", "ASECWT"), 4, 0)

# ---- Made-up example data -------------------------------------------------------------------
# Every value below comes from a random number generator with invented probabilities. No survey
# record was used. Only the variable names and codes are those of the real files.
set.seed(2024)


n <- 3000
acs <- data.frame(
  SERIALNO = sprintf("2024XX%07d", sort(sample(1e6, n))),
  SPORDER  = 1L,
  YEAR     = 2024L,
  STATE    = 4L,
  PUMA     = sample(az_puma_crosswalk$PUMA[az_puma_crosswalk$puma_vintage == 2020], n, replace = TRUE),
  AGEP     = sample(0:94, n, replace = TRUE, prob = c(rep(1, 65), seq(0.95, 0.1, length.out = 30))),
  SEX      = sample(1:2, n, replace = TRUE)
)
acs$HISP  <- ifelse(runif(n) < 0.3, 2L, 1L)
acs$RAC1P <- sample(c(1, 2, 3, 6, 8, 9), n, replace = TRUE, prob = c(60, 8, 6, 6, 8, 12))

# Schooling: a score that rises with age up to 25, plus noise, cut into the SCHL codes
score <- 14 + 3 * (acs$SEX == 2) * 0.2 - 1.5 * (acs$HISP == 2) + 1.5 * (acs$RAC1P == 6) + rnorm(n, 4, 3.5)
acs$SCHL <- as.integer(pmin(pmax(round(score), 1), 24))
acs$SCHL <- as.integer(pmin(acs$SCHL, pmax(acs$AGEP - 2, 1)))
acs$SCHL[acs$AGEP < 3] <- NA

in_school <- acs$AGEP >= 3 & runif(n) < ifelse(acs$AGEP < 18, 0.95, ifelse(acs$AGEP < 25, 0.45, 0.04))
acs$SCH <- ifelse(acs$AGEP < 3, NA, ifelse(!in_school, 1L, ifelse(runif(n) < 0.85, 2L, 3L)))

works <- runif(n) < ifelse(acs$AGEP < 25, 0.55, ifelse(acs$AGEP < 65, 0.75, 0.2))
acs$ESR <- ifelse(acs$AGEP < 16, NA, ifelse(works, 1L, ifelse(runif(n) < 0.15, 3L, 6L)))

other_language <- acs$AGEP >= 5 & runif(n) < ifelse(acs$HISP == 2, 0.65, 0.1)
acs$ENG <- ifelse(other_language, sample(1:4, n, replace = TRUE, prob = c(65, 17, 12, 6)), NA)

acs$POVPIP <- as.integer(pmin(round(rgamma(n, 2, scale = 140) + 12 * pmax(acs$SCHL - 16, 0, na.rm = TRUE)), 501))
acs$POVPIP[runif(n) < 0.02] <- NA                                  # group quarters
acs$PINCP <- ifelse(acs$AGEP < 15, NA, round(ifelse(works, 1, 0.35) * rlnorm(n, 10.2 + 0.05 * pmax(acs$SCHL - 12, 0, na.rm = TRUE), 0.7), -2))

difficulty <- function(p_young, p_old, age_min) {
  x <- ifelse(runif(n) < ifelse(acs$AGEP >= 65, p_old, p_young), 1L, 2L)
  ifelse(acs$AGEP < age_min, NA, x)
}
acs$DDRS <- difficulty(0.02, 0.07, 5)
acs$DEAR <- difficulty(0.02, 0.13, 0)
acs$DEYE <- difficulty(0.02, 0.06, 0)
acs$DOUT <- difficulty(0.03, 0.12, 15)
acs$DPHY <- difficulty(0.04, 0.2, 5)
acs$DREM <- difficulty(0.04, 0.08, 5)

# Weight and 80 replicate weights
acs$PWGTP <- as.integer(pmax(round(rgamma(n, 6, scale = 17)), 1))
for (r in 1:80) {
  acs[[paste0("PWGTP", r)]] <- as.integer(pmax(round(acs$PWGTP * sample(c(0.3, 1, 1.7), n, replace = TRUE, prob = c(1, 2, 1))), 0))
}
acs_example <- acs
attr(acs_example, "stm_recipe") <- list(source = "acs_example", mutate = list())

# CPS: 250 people in each of 12 months
m <- 250 * 12
cps <- data.frame(
  YEAR     = 2024L,
  MONTH    = rep(1:12, each = 250),
  STATEFIP = 4L,
  COUNTY   = sample(c(0, 4013, 4019, 4021, 4025, 4027), m, replace = TRUE, prob = c(10, 55, 16, 8, 5, 6)),
  WTFINL   = round(rgamma(m, 8, scale = 3600), 4),
  AGE      = sample(16:85, m, replace = TRUE),
  SEX      = sample(1:2, m, replace = TRUE),
  RACE     = sample(c(100, 200, 300, 651, 801), m, replace = TRUE, prob = c(74, 9, 6, 6, 5)),
  HISPAN   = sample(c(0, 100, 200, 600), m, replace = TRUE, prob = c(68, 28, 1, 3))
)
cps$EDUC      <- sample(c(20, 50, 73, 81, 91, 92, 111, 123), m, replace = TRUE, prob = c(4, 6, 30, 17, 6, 7, 19, 11))
cps$PROFCERT  <- ifelse(runif(m) < 0.1 + 0.12 * (cps$EDUC >= 91), 2L, 1L)
cps$STATECERT <- ifelse(cps$PROFCERT == 1, 99L, ifelse(runif(m) < 0.85, 2L, 1L))
cps$DIFFANY   <- ifelse(runif(m) < 0.1, 2L, 1L)
cps_example <- cps
attr(cps_example, "stm_recipe") <- list(source = "cps_example", mutate = list())

for (name in c("az_puma_crosswalk", "cps_gvf", "cps_npop", "cps_layouts", "acs_example", "cps_example")) {
  save(list = name, file = file.path("data", paste0(name, ".rda")), compress = "xz", version = 3)
}
