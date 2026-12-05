# Ready-made tables for the app: the three parts of the Arizona attainment tables.
# Each is the text that goes into the app's boxes.
table_templates <- function() {
  acs_cols <- "RaceEth = factor(
  case_when(
    HISP > 1 ~ \"Hispanic\",
    RAC1P == 1 ~ \"White\",
    RAC1P == 2 ~ \"Black\",
    RAC1P %in% 3:5 ~ \"Native American\",
    RAC1P %in% 6:7 ~ \"Asian\",
    RAC1P %in% 8:9 ~ \"Other\"
  ),
  levels = c(\"White\", \"Hispanic\", \"Black\", \"Native American\", \"Asian\", \"Other\")
),
English = case_when(
  ENG %in% 3:4 ~ \"Limited English Proficiency\",
  ENG %in% 1:2 ~ \"Proficient in English\"
),
Poverty = case_when(
  POVPIP < 130 ~ \"<130% of FPL\",
  POVPIP >= 130 ~ \">=130% FPL\"
),
Disability = factor(
  if_else(
    DDRS == 1 | DEAR == 1 | DEYE == 1 | DOUT == 1 | DPHY == 1 | DREM == 1,
    \"Has Disability\", \"No Disability\"
  ),
  levels = c(\"No Disability\", \"Has Disability\")
)"
  acs_rows <- "County = az_puma_group(PUMA, YEAR, \"County\"),
BigPUMA = az_puma_group(PUMA, YEAR, \"BigPUMA\")"

  list(
    academic = list(
      label = "Arizona Academic Attainment (ACS)", design = "acs",
      rows = acs_rows, rows_use = "County", cols = acs_cols,
      stat = "AABetter = as.numeric(SCHL >= 20)", stat_use = "AABetter",
      filter = "AGEP >= 25 & AGEP <= 64", row_total = "Arizona Total",
      title = "Percent of persons age 25-64 with an associate's degree or better"
    ),
    youth = list(
      label = "Arizona Opportunity Youth (ACS)", design = "acs",
      rows = acs_rows, rows_use = "County", cols = acs_cols,
      stat = "Disconnected = as.numeric(ESR %in% c(3, 6) & !(SCH %in% c(2, 3)))", stat_use = "Disconnected",
      filter = "AGEP >= 16 & AGEP <= 24", row_total = "Arizona Total",
      title = "Percent of persons age 16-24 neither working nor in school"
    ),
    certificate = list(
      label = "Arizona certificate and no degree (CPS)", design = "gvf",
      rows = "County = factor(
  case_when(
    COUNTY == 4013 ~ \"Maricopa\",
    COUNTY == 4019 ~ \"Pima\",
    COUNTY == 4021 ~ \"Pinal\",
    COUNTY == 4025 ~ \"Yavapai\",
    COUNTY == 4027 ~ \"Yuma\",
    TRUE ~ \"Other Counties\"
  ),
  levels = c(\"Maricopa\", \"Pima\", \"Pinal\", \"Yavapai\", \"Yuma\", \"Other Counties\")
)",
      rows_use = "County",
      cols = "RaceEth = factor(
  case_when(
    HISPAN >= 100 & HISPAN <= 500 ~ \"Hispanic\",
    RACE == 100 ~ \"White\",
    RACE == 200 ~ \"Black\",
    RACE == 300 ~ \"Native American\",
    RACE >= 650 & RACE <= 652 ~ \"Asian\",
    RACE >= 700 ~ \"Other\"
  ),
  levels = c(\"White\", \"Hispanic\", \"Black\", \"Native American\", \"Asian\", \"Other\")
),
Difficulty = factor(
  case_when(DIFFANY == 1 ~ \"No difficulty\", DIFFANY == 2 ~ \"Has difficulty\"),
  levels = c(\"No difficulty\", \"Has difficulty\")
)",
      stat = "NoDegree = EDUC < 91 | (EDUC >= 100 & EDUC <= 110) | (EDUC >= 120 & EDUC <= 122),
NoDegCred = as.numeric((PROFCERT + STATECERT) %in% 3:4 & NoDegree)",
      stat_use = "NoDegCred",
      filter = "AGE >= 25 & AGE <= 64", row_total = "Arizona Total",
      title = "Percent of persons age 25-64 with a certificate or license and no degree"
    )
  )
}
