# 02_ops_clean.R — Read, clean, and sum 4 OPS quarterly CSVs
source(here::here("R", "00_packages.R"))

# --- Read quarterly CSVs ---
ops_dir <- here::here("OPS")
q_files <- paste0("OPS-Data-File-2025-Q", 1:4, ".csv")

ops_raw <- map(q_files, function(f) {
  df <- read_csv(file.path(ops_dir, f), show_col_types = FALSE)
  # Remove blank trailing rows

  df <- df %>% filter(!if_all(everything(), ~is.na(.) | . == ""))
  df
})
names(ops_raw) <- paste0("Q", 1:4)

cat("Rows per quarter:", map_int(ops_raw, nrow), "\n")
cat("Cols per quarter:", map_int(ops_raw, ncol), "\n")

# --- Identify common columns ---
common_cols <- Reduce(intersect, map(ops_raw, names))
cat("Common columns:", length(common_cols), "\n")

# --- Stack into single row per quarter using common columns ---
ops_all <- bind_rows(
  ops_raw$Q1 %>% select(all_of(common_cols)) %>% mutate(quarter = "Q1"),
  ops_raw$Q2 %>% select(all_of(common_cols)) %>% mutate(quarter = "Q2"),
  ops_raw$Q3 %>% select(all_of(common_cols)) %>% mutate(quarter = "Q3"),
  ops_raw$Q4 %>% select(all_of(common_cols)) %>% mutate(quarter = "Q4")
)

# --- Hidden cells (-99) ---
# OHA hides counts under 12 and may hide further cells so that hidden values
# cannot be back-calculated. A hidden cell has no known upper limit, so every
# annual count that includes a hidden quarter is a lower bound.
ops_hidden <- ops_all %>%
  mutate(across(where(is.numeric), ~!is.na(.) & . == -99))

# --- Replace -99 with NA ---
ops_all <- ops_all %>%
  mutate(across(where(is.numeric), ~if_else(. == -99, NA_real_, .)))

# --- Service volume summary ---
service_summary <- ops_all %>%
  summarise(
    total_clients    = sum(ClientsServed, na.rm = TRUE),
    total_individual = sum(IndividualAdministrationSessions, na.rm = TRUE),
    total_group      = sum(GroupAdministrationSessions, na.rm = TRUE),
    total_denials    = sum(DeniedPsilocybinServicesTotal, na.rm = TRUE),
    adverse_behavioral = sum(AdverseBehavioralReactions, na.rm = TRUE),
    severe_behavioral  = sum(SevereBehavioralReactions, na.rm = TRUE),
    adverse_medical    = sum(AdverseMedicalReactions, na.rm = TRUE),
    severe_medical     = sum(SevereMedicalReactions, na.rm = TRUE),
    post_session       = sum(PostSessionReactions, na.rm = TRUE)
  ) %>%
  mutate(
    total_sessions = total_individual + total_group,
    total_adverse  = adverse_behavioral + severe_behavioral +
                     adverse_medical + severe_medical
  )

cat("\nService summary:\n")
print(as.data.frame(service_summary))

# ===========================================================
# DEMOGRAPHICS: sum across quarters, compute respondent %
# ===========================================================

sum_cols <- function(col_names) {
  # Sum a set of columns across all 4 quarters
  ops_all %>%
    summarise(across(all_of(col_names), ~sum(., na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "column", values_to = "n")
}

# --- AGE (select one) ---
age_cols <- c("Under21", "Age21_24", "Age25_29", "Age30_34", "Age35_39",
              "Age40_44", "Age45_49", "Age50_54", "Age55_59", "Age60_64",
              "Age65_69", "Age70_74", "Age75_79", "Age80_84", "Age85Older",
              "NoAgeAnswer")
ops_age <- sum_cols(intersect(age_cols, common_cols))

# --- SEX (select one) ---
sex_cols <- c("Female", "Male", "Intersex", "SexDontKnow",
              "SexDontUnderstand", "SexNoAnswer", "SexNotListed")
ops_sex <- sum_cols(intersect(sex_cols, common_cols))

# --- INCOME (select one) ---
income_cols <- c("Income0_11000", "Income11001_44725", "Income44726_95375",
                 "Income95376_182100", "Income182101_231250",
                 "Income231251_578125", "Income578126More",
                 "NoAnswerForIncome")
ops_income <- sum_cols(intersect(income_cols, common_cols))

# --- RACE AND ETHNICITY (check all that apply) ---
# One client can check several boxes, so these categories are not mutually
# exclusive. The PrimaryIdentity* columns are not used: they hold a follow-up
# question for clients who checked more than one category (PrimaryIdentityNA =
# "I only checked one category").
race_groups <- list(
  "Hispanic or Latino" = c("CentralAmerican", "Mexican", "SouthAmerican", "OtherHispanic"),
  "Native Hawaiian or Pacific Islander" = c("ChamoruChamorro", "Marshallese",
    "CommunitiesOfTheMicronesianRegion", "NativeHawaiian", "Samoan", "OtherPacificIslander"),
  "White" = c("EasternEuropean", "Slavic", "WesternEuropean", "OtherWhite"),
  "American Indian or Alaska Native" = c("AmericanIndian", "AlaskaNative",
    "CanadianInnuitMetisFirstNation", "IndigenousMexicanCentralAmericanSouthAmerican"),
  "Black or African American" = c("AfricanAmerican", "AfroCaribbean", "Ethiopian", "Somali",
    "OtherAfrican", "OtherBlack"),
  "Middle Eastern or North African" = c("MiddleEastern", "NorthAfrican"),
  "Asian" = c("AsianIndian", "Cambodian", "Chinese", "Myanmar", "FilipinoA", "Hmong",
    "Japanese", "Korean", "Laotian", "SouthAsian", "Vietnamese", "OtherAsian")
)
stopifnot(all(unlist(race_groups) %in% common_cols))

# --- GEOGRAPHY (select one) ---
geo_cols <- c(common_cols[common_cols %in% c(
  "Baker", "Benton", "Clackamas", "Clatsop", "Columbia", "Coos", "Crook",
  "Curry", "Deschutes", "Douglas", "Gilliam", "Grant", "Harney", "HoodRiver",
  "Jackson", "Jefferson", "Josephine", "Klamath", "Lake", "Lane", "Lincoln",
  "Linn", "Malheur", "Marion", "Morrow", "Multnomah", "Polk", "Sherman",
  "Tillamook", "Umatilla", "Union", "Wallowa", "Wasco", "Washington",
  "Wheeler", "Yamhill")],
  "OtherInsideUS", "OutsideUS", "NoAnswerForCounty")
ops_geo <- sum_cols(intersect(geo_cols, common_cols))

# --- VISIT REASONS (select all that apply) ---
vr_cols <- common_cols[grepl("^VisitReason", common_cols)]
ops_visit <- sum_cols(vr_cols)

# --- SEXUAL ORIENTATION ---
so_cols <- c("SameGenderLoving", "Lesbian", "Gay", "Bisexual", "Pansexual",
             "Straight", "Asexual", "Queer", "QuestioningSexualOrientation",
             "SexualOrientationNotListed", "SexualOrientationDontKnow",
             "SexualOrientationDontUnderstand", "SexualOrientationNoAnswer")
ops_orientation <- sum_cols(intersect(so_cols, common_cols))

# --- GENDER IDENTITY ---
gi_cols <- c("WomanGirl", "ManBoy", "NonBinary", "Agender", "Bigender",
             "Demiboy", "Demigirl", "Genderfluid", "Genderqueer",
             "QuestioningGender", "GenderNotListed",
             "GenderSpecificToEthnicity", "GenderDontKnow",
             "GenderDontUnderstand", "GenderNoAnswer")
ops_gender <- sum_cols(intersect(gi_cols, common_cols))

# --- ADVERSE EVENTS (already in service_summary) ---

# --- DISABILITY (Yes/No per domain) ---
disability_domains <- c("Deaf", "Blind", "DifficultyWalking",
                        "DifficultyConcentrating", "DifficultyDressingOrBathing",
                        "DifficultyLearning", "DifficultyCommunicating",
                        "DifficultyErrandsAlone", "DifficultyWithMoods")
disability_cols <- paste0(rep(disability_domains, each = 4),
                          c("Yes", "No", "DontKnow", "NoAnswer"))
ops_disability <- sum_cols(intersect(disability_cols, common_cols))

# --- LANGUAGE (select one) ---
spoken_cols <- common_cols[grepl("^Spoken", common_cols)]
ops_language <- sum_cols(spoken_cols)

# ===========================================================
# Compute respondent denominators and percentages
# ===========================================================

add_pct <- function(df, nonresponse_patterns) {
  # Remove non-response rows, compute denominator, add pct
  respondents <- df %>%
    filter(!grepl(nonresponse_patterns, column, ignore.case = TRUE))
  denom <- sum(respondents$n, na.rm = TRUE)

  df %>%
    mutate(
      respondent_denom = denom,
      pct = if_else(n > 0 & !grepl(nonresponse_patterns, column, ignore.case = TRUE),
                    n / denom * 100, NA_real_)
    )
}

ops_age     <- add_pct(ops_age,     "NoAge|Answer")
ops_sex     <- add_pct(ops_sex,     "NoAnswer|DontKnow|DontUnderstand|NotListed")
ops_income  <- add_pct(ops_income,  "NoAnswer")
ops_geo     <- add_pct(ops_geo,     "NoAnswer")
ops_visit   <- add_pct(ops_visit,   "DontKnow|NoAnswer")
ops_orientation <- add_pct(ops_orientation, "NoAnswer|DontKnow|DontUnderstand")
ops_gender  <- add_pct(ops_gender,  "NoAnswer|DontKnow|DontUnderstand")

# Race and ethnicity: the number of respondents cannot be read from the file,
# because one client can check several boxes. Denominator: respondents to the
# sex item (Female + Male), as for visit reasons (see 05_figure.R).
race_denom <- ops_sex %>%
  filter(column %in% c("Female", "Male")) %>%
  summarise(n = sum(n)) %>% pull(n)

shown_n  <- function(cols) sum(as.matrix(ops_all[, cols]), na.rm = TRUE)
hidden_n <- function(cols) sum(as.matrix(ops_hidden[, cols]))

# Seven broad groups
ops_race <- imap_dfr(race_groups, function(cols, g) {
  shown   <- shown_n(cols)
  largest <- max(map_dbl(cols, shown_n))
  tibble(group = g, subcategories = length(cols),
         selections_shown = shown,          # one client can add more than one selection
         largest_subcategory_n = largest,   # at least this many clients selected the group
         hidden_cells = hidden_n(cols),     # subcategory-quarter cells with no count shown
         largest_subcategory_pct = largest / race_denom * 100,
         selections_shown_pct = shown / race_denom * 100)
})

# Subcategories with at least one shown count (lower bound if a quarter is hidden)
ops_race_sub <- map_dfr(unlist(race_groups), function(col)
  tibble(column = col, n_shown = shown_n(col), quarters_hidden = hidden_n(col),
         pct = shown_n(col) / race_denom * 100)) %>%
  filter(n_shown > 0)

cat(sprintf("\n--- OPS Race and ethnicity, check all that apply (denominator %s) ---\n",
            format(race_denom, big.mark = ",")))
print(as.data.frame(ops_race))
print(as.data.frame(ops_race_sub))
cat("Did not want to answer:",
    sum(ops_all$RacialIdentitiesDontWantToAnswer, na.rm = TRUE), "\n")

# Disability: compute % Yes among Yes+No respondents per domain
ops_disability_summary <- tibble(
  domain = disability_domains,
  yes = map_dbl(disability_domains, ~{
    v <- ops_disability %>% filter(column == paste0(.x, "Yes")) %>% pull(n)
    if (length(v) == 0) 0 else v
  }),
  no = map_dbl(disability_domains, ~{
    v <- ops_disability %>% filter(column == paste0(.x, "No")) %>% pull(n)
    if (length(v) == 0) 0 else v
  })
) %>%
  mutate(
    respondents = yes + no,
    pct = if_else(respondents > 0, yes / respondents * 100, NA_real_),
    # Labels follow the wording of the 2025 intake form
    label = case_when(
      domain == "DifficultyWithMoods"          ~ "Serious difficulty with mood, intense feelings, controlling behavior, or delusions or hallucinations",
      domain == "DifficultyConcentrating"      ~ "Serious difficulty concentrating, remembering, or making decisions",
      domain == "DifficultyErrandsAlone"       ~ "Difficulty doing errands alone",
      domain == "DifficultyWalking"            ~ "Serious difficulty walking or climbing stairs",
      domain == "DifficultyLearning"           ~ "Serious difficulty learning",
      domain == "DifficultyCommunicating"      ~ "Serious difficulty communicating",
      domain == "DifficultyDressingOrBathing"  ~ "Difficulty dressing or bathing",
      domain == "Deaf"                         ~ "Deaf or serious difficulty hearing",
      domain == "Blind"                        ~ "Blind or serious difficulty seeing"
    ),
    # Quarters in which the "Yes" count is hidden; 4 means no count was published
    yes_hidden = map_dbl(domain, ~hidden_n(paste0(.x, "Yes")))
  )

cat("\n--- OPS Disability ---\n")
print(ops_disability_summary)

# --- Average client uses (weighted across quarters) ---
avg_uses_weighted <- ops_all %>%
  summarise(
    weighted_avg = sum(ClientsServed * AverageClientUses, na.rm = TRUE) /
                   sum(ClientsServed, na.rm = TRUE)
  ) %>%
  pull(weighted_avg)
cat("\nWeighted average client uses:", round(avg_uses_weighted, 2), "\n")

cat("\n--- OPS Age ---\n")
print(ops_age)
cat("\n--- OPS Sex ---\n")
print(ops_sex)
cat("\n--- OPS Income ---\n")
print(ops_income)
cat("\n--- OPS Visit Reasons (top 15) ---\n")
print(ops_visit %>% filter(!is.na(pct)) %>% arrange(desc(pct)) %>% head(15))

# ===========================================================
# Service denials by reason
# Reported as counts only (no percentages).
# Note: the reasons do not sum to the reported total.
# ===========================================================
denial_cols <- c(
  "DeniedDueToClientRequestedInconsistentBusinessModel",
  "DeniedDueToClientIsIneligible",
  "DeniedDueToClientIsIntoxicated",
  "DeniedDueToClientExhibitedConcerningBehaviors",
  "DeniedDueToOtherReasons"
)
denial_summary <- ops_all %>%
  summarise(across(all_of(denial_cols), ~sum(., na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "reason", values_to = "n") %>%
  mutate(
    label = case_when(
      grepl("Inconsistent", reason)  ~ "Inconsistent with business model",
      grepl("Ineligible", reason)    ~ "Client ineligible",
      grepl("Intoxicated", reason)   ~ "Client intoxicated",
      grepl("Concerning", reason)    ~ "Concerning behaviors",
      grepl("Other", reason)         ~ "Other reasons"
    )
  )

# ===========================================================
# Table 2: Service and safety summary (CSV export)
# Post-session reactions are a separate category: they are not
# part of the four reaction types counted during sessions
# ===========================================================
total_encounters <- service_summary$total_clients
total_sessions   <- service_summary$total_sessions
total_denials    <- service_summary$total_denials

table2 <- tribble(
  ~category,        ~characteristic,                        ~n,      ~denominator,  ~pct,
  "Service volume", "Client-quarter encounters",            total_encounters, NA,    NA,
  "Service volume", "Individual administration sessions",   service_summary$total_individual, total_sessions, service_summary$total_individual / total_sessions * 100,
  "Service volume", "Group administration sessions",        service_summary$total_group, total_sessions, service_summary$total_group / total_sessions * 100,
  "Service volume", "Total sessions",                       total_sessions, NA, NA,
  "Service volume", "Mean psilocybin dose (mg)",            24.5, NA, NA,
  "Service volume", "Mean encounters per client",            round(avg_uses_weighted, 2), NA, NA,
  "Reactions during sessions", "Adverse behavioral reactions",         service_summary$adverse_behavioral, total_encounters, service_summary$adverse_behavioral / total_encounters * 100,
  "Reactions during sessions", "Severe adverse behavioral reactions",  service_summary$severe_behavioral, total_encounters, service_summary$severe_behavioral / total_encounters * 100,
  "Reactions during sessions", "Adverse medical reactions",            service_summary$adverse_medical, total_encounters, service_summary$adverse_medical / total_encounters * 100,
  "Reactions during sessions", "Severe adverse medical reactions",     service_summary$severe_medical, total_encounters, service_summary$severe_medical / total_encounters * 100,
  "Reactions during sessions", "Reactions during sessions, total",     service_summary$total_adverse, total_encounters, service_summary$total_adverse / total_encounters * 100,
  "Post-session reactions", "Post-session reactions",       service_summary$post_session, total_encounters, service_summary$post_session / total_encounters * 100,
  "Service denials","Inconsistent with business model",     denial_summary$n[denial_summary$label == "Inconsistent with business model"], NA, NA,
  "Service denials","Client ineligible",                    denial_summary$n[denial_summary$label == "Client ineligible"], NA, NA,
  "Service denials","Client intoxicated",                   denial_summary$n[denial_summary$label == "Client intoxicated"], NA, NA,
  "Service denials","Concerning behaviors",                 denial_summary$n[denial_summary$label == "Concerning behaviors"], NA, NA,
  "Service denials","Other reasons",                        denial_summary$n[denial_summary$label == "Other reasons"], NA, NA,
  "Service denials","Total denials",                        total_denials, NA, NA,
) %>%
  bind_rows(
    ops_disability_summary %>%
      mutate(
        category = "Disability",
        characteristic = label,
        n = yes,
        denominator = respondents
      ) %>%
      select(category, characteristic, n, denominator, pct)
  )

cat("\n--- Table 2: Service and Safety ---\n")
print(table2, n = 30)

write_csv(table2, here::here("output", "tables", "table2_service_safety.csv"))
cat("\nSaved to output/tables/table2_service_safety.csv\n")

# --- Save ---
save(ops_age, ops_sex, ops_income, ops_race, ops_race_sub, ops_geo,
     ops_visit, ops_orientation, ops_gender, ops_language,
     ops_disability, ops_disability_summary, avg_uses_weighted,
     service_summary, denial_summary, ops_all, ops_hidden,
     file = here::here("output", "ops_processed.RData"))
cat("\nSaved to output/ops_processed.RData\n")
