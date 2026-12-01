# 00_nsduh_prepare.R — Build the NSDUH analysis file from the 2025 public-use file
# Run once, before 01_nsduh_setup.R.
# Input:  NSDUH/NSDUH_2025.RData (object NSDUH_2025; see NSDUH/README.md)
# Output: NSDUH/nsduh_analysis_ready_2025.RData (object nsduh_adults: adults aged 18 or older)
source(here::here("R", "00_packages.R"))

load(here::here("NSDUH", "NSDUH_2025.RData"))
raw <- NSDUH_2025
names(raw) <- toupper(names(raw))

# Adults aged 18 or older. The design is built on all adults in 01_nsduh_setup.R and
# then subset to ages 21 or older, so that variance estimation keeps the full design.
d <- raw[raw$AGE3 >= 4, ]
yn <- function(x) factor(ifelse(x == 1, "Yes", "No"), levels = c("No", "Yes"))

nsduh_adults <- data.frame(
  QUESTID2  = d$QUESTID2,
  ANALWT2_C = d$ANALWT2_C,                  # final person-level analysis weight
  VESTR_C   = d$VESTR_C,                    # variance stratum
  VEREP     = d$VEREP,                      # variance primary sampling unit
  AGE3      = d$AGE3,
  psilocybin_yr = yn(d$PSILCYYR),           # past-year psilocybin use
  sex      = factor(d$IRSEX, levels = 1:2, labels = c("Male", "Female")),
  race_eth = factor(d$NEWRACE2, levels = c(1, 2, 7, 5, 3, 4, 6),
                    labels = c("NH White", "NH Black", "Hispanic", "NH Asian",
                               "NH Native American", "NH Pacific Islander", "NH Multiracial")),
  income   = factor(d$INCOME, levels = 1:4,  # total family income
                    labels = c("<$20K", "$20-49K", "$50-74K", "$75K+")),
  mde               = yn(d$IRAMDEYR),       # past-year major depressive episode
  spd               = yn(d$SPDPSTYR),       # past-year serious psychological distress
  suicidal_ideation = yn(d$IRSUICTHNK),     # past-year serious thoughts of suicide
  any_sud           = as.integer(d$UD5ILALANY),  # past-year alcohol or drug use disorder (DSM-5)
  mh_treatment      = yn(d$MHTRTPY3),       # past-year mental health treatment
  stringsAsFactors = FALSE
)
stopifnot(!anyNA(nsduh_adults),
          nrow(nsduh_adults) == 41588,
          sum(nsduh_adults$AGE3 >= 5) == 36958,
          sum(nsduh_adults$AGE3 >= 5 & nsduh_adults$psilocybin_yr == "Yes") == 1112)

save(nsduh_adults, file = here::here("NSDUH", "nsduh_analysis_ready_2025.RData"))
cat("Saved NSDUH/nsduh_analysis_ready_2025.RData:", nrow(nsduh_adults), "adults aged 18 or older\n")
