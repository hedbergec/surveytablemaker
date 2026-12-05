# Builds the example data sets in data/. Run from the package root: Rscript data-raw/make_data.R
#
# Every value below comes from a random number generator with invented probabilities. No survey
# record was used. Only the variable names and codes are those of the real files, so that code
# written for the examples works on real files.

states <- c(4, 6, 8, 32, 35, 49)             # six western states, by FIPS code
state_prob <- c(8, 40, 6, 4, 3, 4)

# ---- ACS PUMS person file: two years, 3,000 people each ----------------------------------------

make_acs <- function(year, n) {
  acs <- data.frame(
    SERIALNO = sprintf("%dHU%07d", year, sort(sample(1e6, n))),
    SPORDER  = 1L,
    YEAR     = as.integer(year),
    STATE    = as.integer(sample(states, n, replace = TRUE, prob = state_prob)),
    PUMA     = as.integer(sample(c(100, 101, 102, 103, 200, 201, 300, 400, 500, 600), n, replace = TRUE)),
    AGEP     = sample(0:94, n, replace = TRUE, prob = c(rep(1, 65), seq(0.95, 0.1, length.out = 30))),
    SEX      = sample(1:2, n, replace = TRUE)
  )
  acs$HISP  <- ifelse(runif(n) < 0.3, 2L, 1L)
  acs$RAC1P <- sample(c(1, 2, 3, 6, 8, 9), n, replace = TRUE, prob = c(60, 8, 6, 6, 8, 12))

  # Schooling: a score plus noise, cut into the SCHL codes; a little higher in the later year
  score <- 14 + 0.6 * (acs$SEX == 2) - 1.5 * (acs$HISP == 2) + 1.5 * (acs$RAC1P == 6) +
    0.4 * (year - 2023) + rnorm(n, 4, 3.5)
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
  acs$PINCP <- ifelse(acs$AGEP < 15, NA,
                      round(ifelse(works, 1, 0.35) * rlnorm(n, 10.2 + 0.05 * pmax(acs$SCHL - 12, 0, na.rm = TRUE), 0.7), -2))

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
    acs[[paste0("PWGTP", r)]] <- as.integer(pmax(round(acs$PWGTP * sample(c(0.3, 1, 1.7), n, replace = TRUE,
                                                                          prob = c(1, 2, 1))), 0))
  }
  acs
}

set.seed(2024)
acs <- rbind(make_acs(2023, 3000), make_acs(2024, 3000))
n <- nrow(acs)

# ---- CPS basic monthly, IPUMS extract: households interviewed in several months --------------------
# A household is in the CPS for 4 months, out for 8, and in for 4 more, so in one calendar year it is
# in up to 4 monthly files. CPSID identifies the household across months.

households <- 420
hh <- data.frame(
  CPSID    = sprintf("2024%010d", sort(sample(1e9, households))),
  STATEFIP = as.integer(sample(states, households, replace = TRUE, prob = state_prob)),
  size     = sample(1:4, households, replace = TRUE, prob = c(30, 35, 20, 15)),
  first    = sample(1:12, households, replace = TRUE)
)
hh$COUNTY <- ifelse(runif(households) < 0.35, 0L, as.integer(hh$STATEFIP * 1000 + sample(c(1, 13, 19, 25, 27), households, replace = TRUE)))
hh$HWEIGHT <- rgamma(households, 8, scale = 3600)

people <- hh[rep(seq_len(households), hh$size), ]
people$PERNUM <- as.integer(stats::ave(seq_len(nrow(people)), people$CPSID, FUN = seq_along))
m <- nrow(people)
people$AGE    <- sample(16:85, m, replace = TRUE)
people$SEX    <- sample(1:2, m, replace = TRUE)
people$RACE   <- sample(c(100, 200, 300, 651, 801), m, replace = TRUE, prob = c(74, 9, 6, 6, 5))
people$HISPAN <- sample(c(0, 100, 200, 600), m, replace = TRUE, prob = c(68, 28, 1, 3))
people$EDUC   <- sample(c(20, 50, 73, 81, 91, 92, 111, 123), m, replace = TRUE, prob = c(4, 6, 30, 17, 6, 7, 19, 11))
people$PROFCERT  <- ifelse(runif(m) < 0.1 + 0.12 * (people$EDUC >= 91), 2L, 1L)
people$STATECERT <- ifelse(people$PROFCERT == 1, 99L, ifelse(runif(m) < 0.85, 2L, 1L))
people$DIFFANY   <- ifelse(runif(m) < 0.1, 2L, 1L)

# Each person is in the file once for each month the household was interviewed this year
months <- lapply(seq_len(m), function(i) {
  k <- people$first[i] + 0:3
  k[k <= 12]
})
cps <- people[rep(seq_len(m), lengths(months)), ]
cps$MONTH <- as.integer(unlist(months))
cps$YEAR <- 2024L
cps$WTFINL <- round(cps$HWEIGHT * runif(nrow(cps), 0.9, 1.1), 4)

# ---- Detailed codes -------------------------------------------------------------------------
# The draws above use one code for each broad group (for example HISP = 2 for every Hispanic
# person). Here each group is spread over the detailed codes of the real files, so that the example
# recodes must handle every code, as they would with real data. A second seed keeps the values
# drawn above as they were.
set.seed(2025)

# Replace the code `from` in x with codes drawn from `to`
spread <- function(x, from, to, prob) {
  k <- which(x == from)
  x[k] <- sample(to, length(k), replace = TRUE, prob = prob)
  x
}

# ACS codes: 2024 PUMS Data Dictionary
acs$HISP  <- spread(acs$HISP, 2, 2:24,                                  # 2 Mexican ... 24 all other
                    c(82, 2, 1.5, 0.5, 0.3, 2, 1, 0.3, 0.2, 2.5, 0.5, 0.3, 0.2, 0.3,
                      1.2, 0.3, 0.1, 0.8, 0.1, 0.6, 0.2, 1, 2))
acs$RAC1P <- spread(acs$RAC1P, 3, 3:5, c(78, 2, 20))                    # American Indian, Alaska Native, tribes
acs$RAC1P <- spread(acs$RAC1P, 6, 6:7, c(90, 10))                       # Asian, Pacific Islander
acs$ESR   <- spread(acs$ESR, 1, c(1, 2, 4, 5), c(94, 4, 1.8, 0.2))      # employed: civilian or armed forces
acs$LANX  <- ifelse(acs$AGEP < 5, NA, ifelse(is.na(acs$ENG), 2L, 1L))   # 1 speaks another language, 2 only English
acs$DIS   <- ifelse(rowSums(acs[, c("DDRS", "DEAR", "DEYE", "DOUT", "DPHY", "DREM")] == 1, na.rm = TRUE) > 0,
                    1L, 2L)                                             # 1 with a disability, 2 without
for (v in c("HISP", "RAC1P", "ESR")) acs[[v]] <- as.integer(acs[[v]])

# Replicate weights: each one is the person weight times a successive difference factor (1 - 1/sqrt(2), 1 or
# 1 + 1/sqrt(2), as in the ACS), perturbed by random noise of up to 15 percent, so that no replicate weight is a
# simple multiple of the person weight. A separate seed, with the random state put back afterwards, leaves every other
# value as it was.
saved_seed <- .Random.seed
set.seed(2026)
factors <- c(1 - 2^-0.5, 1, 1 + 2^-0.5)
for (r in 1:80) {
  factor <- sample(factors, nrow(acs), replace = TRUE, prob = c(1, 2, 1))
  noise <- runif(nrow(acs), 0.85, 1.15)
  acs[[paste0("PWGTP", r)]] <- as.integer(pmax(round(acs$PWGTP * factor * noise), 0))
}
assign(".Random.seed", saved_seed, envir = globalenv())

first <- c("SERIALNO", "SPORDER", "YEAR", "STATE", "PUMA", "AGEP", "SEX", "HISP", "RAC1P", "SCHL", "SCH",
           "ESR", "LANX", "ENG", "POVPIP", "PINCP", "DIS", "DDRS", "DEAR", "DEYE", "DOUT", "DPHY", "DREM")
acs <- acs[, c(first, setdiff(names(acs), first))]
rownames(acs) <- NULL
acs_example <- acs
attr(acs_example, "stm_recipe") <- list(source = "acs_example", note = NULL, steps = list())

# IPUMS CPS codes: the codebook that comes with each extract
cps$HISPAN <- spread(cps$HISPAN, 100, c(100, 102, 103, 104, 108, 109, 300, 400, 500),
                     c(84, 5, 2, 2, 2, 1, 1.5, 0.5, 2))                 # Mexican origins, Cuban, Dominican, Salvadoran
cps$HISPAN <- spread(cps$HISPAN, 600, c(600, 610, 611, 612), c(30, 10, 35, 25))  # other Hispanic origins
cps$RACE   <- spread(cps$RACE, 651, 651:652, c(88, 12))                 # Asian only, Pacific Islander only
cps$RACE   <- spread(cps$RACE, 801, c(801, 802, 803, 804, 805, 810, 820),
                     c(25, 35, 20, 4, 6, 5, 5))                         # two or more races
cps$EDUC   <- spread(cps$EDUC, 20, c(2, 10, 20, 30, 40), c(10, 15, 25, 25, 25))  # grade 9 or less
cps$EDUC   <- spread(cps$EDUC, 50, c(50, 60, 71), c(35, 40, 25))        # grades 10 to 12, no diploma
cps$EDUC   <- spread(cps$EDUC, 123, 123:125, c(78, 12, 10))             # master's, professional, doctorate
for (v in c("HISPAN", "RACE", "EDUC")) cps[[v]] <- as.integer(cps[[v]])

cps <- cps[order(cps$MONTH, cps$CPSID, cps$PERNUM), c("YEAR", "MONTH", "CPSID", "PERNUM", "STATEFIP", "COUNTY",
                                                      "WTFINL", "AGE", "SEX", "RACE", "HISPAN", "EDUC", "PROFCERT",
                                                      "STATECERT", "DIFFANY")]
rownames(cps) <- NULL
cps_example <- cps
attr(cps_example, "stm_recipe") <- list(source = "cps_example", note = NULL, steps = list())

for (name in c("acs_example", "cps_example")) {
  save(list = name, file = file.path("data", paste0(name, ".rda")), compress = "xz", version = 3)
}
