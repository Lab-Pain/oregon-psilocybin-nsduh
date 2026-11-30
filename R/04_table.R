# 04_table.R — Table 1: Demographic comparison NSDUH vs OPS
source(here::here("R", "00_packages.R"))

load(here::here("output", "harmonized.RData"))
load(here::here("output", "nsduh_processed.RData"))
load(here::here("output", "ops_processed.RData"))

# --- Format for publication ---
# NSDUH: survey-weighted % (unweighted n)
# OPS: % (n). A count that includes a hidden quarter is a lower bound.
fmt_nsduh <- function(n, pct) {
  sprintf("%.1f%% (%s)", pct, format(n, big.mark = ",", trim = TRUE))
}
fmt_ops <- function(n, pct) {
  sprintf("%.1f%% (%s)", pct, format(n, big.mark = ",", trim = TRUE))
}

# One table row. A blank cell means the item is not reported for that source.
make_row <- function(variable, category, nsduh = "", ops = "") {
  tibble(
    Variable = variable,
    Category = category,
    `NSDUH Past-Year Psilocybin Users` = nsduh,
    `OPS Clients (2025)` = ops
  )
}

# Main comparison (age and sex: same categories both sides; race: NSDUH only)
main_comp <- comparison %>%
  filter(variable != "income") %>%
  mutate(formatted = if_else(
    source == "NSDUH",
    fmt_nsduh(n, pct),
    fmt_ops(n, pct)
  )) %>%
  select(variable, category, source, formatted) %>%
  pivot_wider(names_from = source, values_from = formatted)

# Full income breakdown
nsduh_inc_detail <- income_full %>%
  filter(source == "NSDUH") %>%
  mutate(formatted = fmt_nsduh(n, pct))
ops_inc_detail <- income_full %>%
  filter(source == "OPS") %>%
  mutate(formatted = fmt_ops(n, pct))

# --- Build final table rows ---
rows <- list()

# Age (five bands shared by both sources)
for (cat in c("21-29", "30-34", "35-49", "50-64", "65+")) {
  r <- main_comp %>% filter(variable == "age", category == cat)
  rows[[length(rows) + 1]] <- make_row(
    if (cat == "21-29") "Age, y" else "", cat, r$NSDUH, r$OPS
  )
}

# Sex
for (cat in c("Male", "Female")) {
  r <- main_comp %>% filter(variable == "sex", category == cat)
  rows[[length(rows) + 1]] <- make_row(
    if (cat == "Male") "Sex" else "", cat, r$NSDUH, r$OPS
  )
}

# Race and ethnicity, NSDUH only (mutually exclusive categories)
for (cat in c("White", "Black", "Hispanic", "Asian", "Other")) {
  r <- main_comp %>% filter(variable == "race", category == cat)
  rows[[length(rows) + 1]] <- make_row(
    if (cat == "White") {
      "Race and ethnicity, mutually exclusive categories (NSDUH only)"
    } else "",
    if (cat == "Other") "Other/Multiracial" else cat,
    nsduh = r$NSDUH
  )
}

# Race and ethnicity, OPS only ("check all that apply" item, so one client can
# appear in more than one row). Every subcategory with at least one shown
# count, largest first. Denominator: respondents to the sex item.
race_rows <- ops_race_sub %>%
  arrange(desc(n_shown)) %>%
  mutate(
    label = gsub("([a-z])([A-Z])", "\\1 \\2", column),
    label = if_else(column == "OtherHispanic", "Other Hispanic or Latino", label)
  )
for (i in seq_len(nrow(race_rows))) {
  r <- race_rows[i, ]
  rows[[length(rows) + 1]] <- make_row(
    if (i == 1) {
      "Race and ethnicity, identity selected alone or in combination (OPS only)"
    } else "",
    r$label,
    ops = fmt_ops(r$n_shown, r$pct)
  )
}

# Income: show each source's brackets with full breakdown
rows[[length(rows) + 1]] <- make_row("Household income", "")

# NSDUH brackets
for (cat in c("<$20K", "$20-49K", "$50-74K", "$75K+")) {
  r <- nsduh_inc_detail %>% filter(category == cat)
  rows[[length(rows) + 1]] <- make_row(
    "", cat, nsduh = if (nrow(r) > 0) r$formatted else ""
  )
}

# OPS brackets
for (i in seq_len(nrow(ops_inc_detail))) {
  r <- ops_inc_detail[i, ]
  rows[[length(rows) + 1]] <- make_row("", r$category, ops = r$formatted)
}

# ===========================================================
# OPS-unique: Out-of-state residence
# County counts are hidden in most Oregon counties, so the Oregon
# count and share are lower bounds
# ===========================================================
geo_data <- ops_geo %>% filter(!grepl("NoAnswer", column))
oregon_n <- geo_data %>%
  filter(!column %in% c("OtherInsideUS", "OutsideUS")) %>%
  summarise(n = sum(n, na.rm = TRUE)) %>% pull(n)
other_us <- geo_data %>% filter(column == "OtherInsideUS") %>% pull(n)
outside  <- geo_data %>% filter(column == "OutsideUS") %>% pull(n)
geo_denom <- oregon_n + other_us + outside

rows[[length(rows) + 1]] <- make_row(
  "Residence (OPS only)", "Oregon",
  ops = fmt_ops(oregon_n, oregon_n / geo_denom * 100)
)
rows[[length(rows) + 1]] <- make_row(
  "", "Other US state",
  ops = fmt_ops(other_us, other_us / geo_denom * 100)
)
rows[[length(rows) + 1]] <- make_row(
  "", "International",
  ops = fmt_ops(outside, outside / geo_denom * 100)
)

# ===========================================================
# OPS-unique: Reasons for requesting services (check all that apply)
# Denominator: respondents to the sex item (Female + Male), as in 05_figure.R
# ===========================================================
respondent_n <- ops_sex %>%
  filter(column %in% c("Female", "Male")) %>%
  summarise(n = sum(n)) %>% pull(n)

reason_labels <- c(
  VisitReasonGeneralHealth         = "General health and wellness",
  VisitReasonChangeOfPerspective   = "Change of perspective or motivation",
  VisitReasonExpandedConsciousness = "Expanded consciousness",
  VisitReasonAnxiety               = "Anxiety",
  VisitReasonDepression            = "Depression",
  VisitReasonPTSD                  = "Posttraumatic stress disorder"
)
for (col in names(reason_labels)) {
  reason_n <- ops_visit %>% filter(column == col) %>% pull(n)
  rows[[length(rows) + 1]] <- make_row(
    if (col == names(reason_labels)[1]) {
      "Reasons for requesting services (OPS only)"
    } else "",
    reason_labels[[col]],
    ops = fmt_ops(reason_n, reason_n / respondent_n * 100)
  )
}

# ===========================================================
# NSDUH-unique: Past-year clinical measures
# ===========================================================
# Extract from nsduh_mh (already has weighted_pct for "Yes" category)
add_mh_row <- function(varname, label, is_first = FALSE) {
  r <- nsduh_mh %>% filter(variable == varname, category == "Yes")
  if (nrow(r) == 0) return(NULL)
  make_row(
    if (is_first) "Past-year clinical measures (NSDUH only)" else "",
    label,
    nsduh = fmt_nsduh(r$n, r$weighted_pct)
  )
}

rows[[length(rows) + 1]] <- add_mh_row("mde", "Major depressive episode", TRUE)
rows[[length(rows) + 1]] <- add_mh_row("spd", "Serious psychological distress")
rows[[length(rows) + 1]] <- add_mh_row("suicidal_ideation", "Suicidal ideation")
rows[[length(rows) + 1]] <- add_mh_row("any_sud", "Any substance use disorder")
rows[[length(rows) + 1]] <- add_mh_row("mh_treatment", "Received MH treatment")

# ===========================================================
# OPS-unique: Self-reported disability
# % Yes of Yes + No per domain, as in Table 2 (02_ops_clean.R)
# ===========================================================
for (i in seq_len(nrow(ops_disability_summary))) {
  r <- ops_disability_summary[i, ]
  rows[[length(rows) + 1]] <- make_row(
    if (i == 1) "Self-reported disability (OPS only)" else "",
    r$label,
    # no published count in any quarter: report "Suppressed", not zero
    ops = if (r$yes_hidden == 4) "Suppressed" else fmt_ops(r$yes, r$pct)
  )
}

# Remove NULLs
rows <- rows[!sapply(rows, is.null)]

table1_final <- bind_rows(rows)

cat("\n=== TABLE 1 ===\n")
print(table1_final, n = 80)

# --- Export ---
write_csv(table1_final,
          here::here("output", "tables", "table1_comparison.csv"))
cat("\nSaved to output/tables/table1_comparison.csv\n")

# --- Also save raw comparison numbers for verification ---
write_csv(comparison,
          here::here("output", "tables", "comparison_raw.csv"))
