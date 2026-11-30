# 08_sensitivity.R: Sensitivity analyses and the race and ethnicity tables
#
# Run after scripts 01 to 03. Writes output/tables/r1_*.csv. The r1_ prefix dates from
# the first revision of the manuscript and is kept so that the file names stay the same.
#
#   1. NSDUH weighted and unweighted estimates side by side, for adults 21+ (the main
#      analysis) and for adults 18+ (the analysis as first submitted).
#   2. NSDUH estimates standardized to the OPS age distribution: 4 bands with 50+
#      combined, and 5 bands.
#   3. OPS residence: the Oregon share is a lower bound, because most counties
#      are hidden.
#   4. OPS missingness, split into "no demographic record" and item non-response.
#   5. OPS race and ethnicity ("check all that apply" item): broad groups and
#      subcategories, as built in script 02.
#
# Some files repeat results of scripts 02 to 07 (OPS age and sex, tests, service and
# safety, denials, reasons for use). They are still written so that the set of
# r1_*.csv files is complete.
source(here::here("R", "00_packages.R"))

out_dir <- here::here("output", "tables")
load(here::here("output", "ops_processed.RData"))   # ops_all, ops_hidden, ops_race, ops_race_sub
load(here::here("output", "harmonized.RData"))      # comparison

# Main-analysis NSDUH estimates (script 01), used below as a guard
nsduh_main <- local({
  load(here::here("output", "nsduh_processed.RData"))
  bind_rows(nsduh_demo, nsduh_mh)
})

# =====================================================================
# PART 1. NSDUH 2024: weighted against unweighted, 21+ against 18+
# =====================================================================
# The analysis-ready file is read again. The 18+ estimates and the reweighted designs
# need all adults, and the objects saved by script 01 hold adults 21+ only.
load(here::here("NSDUH", "nsduh_analysis_ready.RData"))

d <- nsduh_adults %>%
  mutate(
    race_5 = fct_collapse(race_eth,
      "White" = "NH White", "Black" = "NH Black", "Hispanic" = "Hispanic",
      "Asian" = "NH Asian",
      "Other" = c("NH Native American", "NH Pacific Islander", "NH Multiracial")),
    # AGE3: 4 = 18-20, 5 = 21-23, 6 = 24-25, 7 = 26-29, 8 = 30-34, 9 = 35-49, 10 = 50-64, 11 = 65+
    age_r1 = cut(AGE3, breaks = c(3.5, 4.5, 7.5, 8.5, 9.5, 10.5, 11.5),
                 labels = c("18-20", "21-29", "30-34", "35-49", "50-64", "65+")),
    age_r1_4 = fct_collapse(age_r1, "50+" = c("50-64", "65+")),
    any_sud_f = factor(any_sud, levels = c(0, 1), labels = c("No", "Yes")),
    psil   = psilocybin_yr == "Yes",
    psil21 = psil & AGE3 >= 5
  )

make_design <- function(data, w = "ANALWT2_C") {
  svydesign(ids = ~VEREP, strata = ~VESTR_C, weights = as.formula(paste0("~", w)),
            data = data, nest = TRUE)
}
des <- make_design(d)

# --- Guard: reproduce the numbers of the first submission (18+) ---
chk_male <- as.numeric(coef(svymean(~sex, subset(des, psil)))["sexMale"]) * 100
stopifnot(sum(d$psil) == 1822, round(chk_male, 1) == 64.0)

n21 <- sum(d$psil21)
N21 <- sum(weights(subset(des, psil21)))
cat(sprintf("NSDUH adults 21+: %s; past-year psilocybin use 21+: n = %s, weighted N = %s\n",
            format(sum(d$AGE3 >= 5), big.mark = ","), format(n21, big.mark = ","),
            format(round(N21), big.mark = ",")))
cat(sprintf("Excluded (aged 18-20): n = %d, weighted N = %s\n",
            sum(d$psil & d$AGE3 == 4),
            format(round(sum(weights(subset(des, psil & AGE3 == 4)))), big.mark = ",")))

vars <- c(age = "age_r1", sex = "sex", race = "race_5", income = "income",
          mde = "mde", spd = "spd", suicidal_ideation = "suicidal_ideation",
          any_sud = "any_sud_f", mh_treatment = "mh_treatment")

# Weighted % with logit 95% CI, per level of a factor, within a subset design
wtd <- function(dsub, v) {
  lv <- levels(droplevels(dsub$variables[[v]]))
  map_dfr(lv, function(l) {
    f <- as.formula(sprintf("~I(%s == '%s')", v, l))
    p <- svyciprop(f, dsub, method = "logit", na.rm = TRUE)
    tibble(variable = v, category = l, pct = as.numeric(p) * 100,
           lo = attr(p, "ci")[1] * 100, hi = attr(p, "ci")[2] * 100)
  })
}
unw <- function(df, v) {
  t <- table(droplevels(df[[v]]), useNA = "no")
  tibble(variable = v, category = names(t), n = as.integer(t),
         unweighted_pct = as.numeric(t) / sum(t) * 100)
}
both <- function(flag, w = "ANALWT2_C") {
  dsub <- subset(make_design(d, w), get(flag))
  map_dfr(vars, function(v) left_join(unw(d[d[[flag]], ], v), wtd(dsub, v),
                                      by = c("variable", "category")))
}

nsduh_18 <- both("psil")
nsduh_21 <- both("psil21")

# --- Guard: the 21+ estimates match the main analysis (script 01) ---
stopifnot(all(nsduh_main$n == nsduh_21$n),
          isTRUE(all.equal(nsduh_main$weighted_pct, nsduh_21$pct)))

# =====================================================================
# PART 2. OPS 2025
# =====================================================================
# Quarter-level counts (hidden cells are NA) and hidden-cell flags come from script 02.
# OHA hides counts under 12 and may hide further cells so that hidden values cannot be
# back-calculated. A hidden cell therefore has no known upper limit, and every OPS
# count below is a lower bound.
num_cols <- setdiff(names(ops_all), "quarter")
val <- ops_all[, num_cols]
hid <- ops_hidden[, num_cols]

tot  <- function(cols) sum(as.matrix(val[, cols]), na.rm = TRUE)
nhid <- function(cols) sum(as.matrix(hid[, cols]))
perq <- function(cols) rowSums(as.matrix(val[, cols, drop = FALSE]), na.rm = TRUE)
span <- function(first, last) num_cols[match(first, num_cols):match(last, num_cols)]

clients <- val$ClientsServed
N_enc   <- sum(clients)

# --- Guard: totals reported in the manuscript ---
stopifnot(N_enc == 5935,
          round(tot("Female") / tot(c("Female", "Male")) * 100, 1) == 58.2,
          tot(c("AdverseBehavioralReactions", "SevereBehavioralReactions",
                "AdverseMedicalReactions", "SevereMedicalReactions")) == 28)

# --- Records with any demographic data (proxy: all answers to the sex item) ---
sex_cols  <- c("Female", "Male", "Intersex", "SexDontKnow", "SexDontUnderstand",
               "SexNoAnswer", "SexNotListed")
rec_q     <- perq(sex_cols)                  # per quarter
N_rec     <- sum(rec_q)
N_sexresp <- tot(c("Female", "Male"))        # respondent proxy used for select-all items

# --- Age and sex in the shared categories (from script 03) ---
ops_age_sex <- comparison %>%
  filter(source == "OPS", variable %in% c("age", "sex")) %>%
  transmute(category = as.character(category), n, pct, variable = as.character(variable))
ops_age5 <- ops_age_sex %>% filter(variable == "age")
ops_sex2 <- ops_age_sex %>% filter(variable == "sex")

# --- Race and ethnicity: ops_race and ops_race_sub come from script 02 ---
race_refused  <- tot("RacialIdentitiesDontWantToAnswer")
race_dontknow <- tot("RacialIdentitiesDontKnowTotal")
primary_na    <- tot("PrimaryIdentityNA")   # "Not applicable. I only checked one category above."

# --- Residence: the Oregon share is a lower bound; the "high" value is approximate ---
# "High" assumes that every record with no residence shown belongs to an Oregon resident
# in a hidden county. The record count is itself a proxy (answers to the sex item).
county_cols <- span("Baker", "Yamhill")
stopifnot(length(county_cols) == 36)
ore_q  <- perq(county_cols)
oth_q  <- val$OtherInsideUS
out_q  <- replace_na(val$OutsideUS, 0)
na_q   <- val$NoAnswerForCounty
shown_q <- ore_q + oth_q + out_q
resid_q <- pmax(rec_q - na_q - shown_q, 0)   # records with no residence shown (hidden cells or blank)
ops_residence <- tibble(
  quantity = c("Oregon, shown", "Other US state", "Outside US", "No answer",
               "Records with no residence shown", "Counties with a shown count (of 36)",
               "Hidden county-quarter cells",
               "Oregon share, low (%)", "Oregon share, high (%)",
               "Outside Oregon, low (%)", "Outside Oregon, high (%)"),
  value = c(sum(ore_q), sum(oth_q), sum(out_q), sum(na_q), sum(resid_q),
            sum(map_dbl(county_cols, tot) > 0), nhid(county_cols),
            sum(ore_q) / sum(shown_q) * 100,
            (sum(ore_q) + sum(resid_q)) / (sum(shown_q) + sum(resid_q)) * 100,
            100 - (sum(ore_q) + sum(resid_q)) / (sum(shown_q) + sum(resid_q)) * 100,
            100 - sum(ore_q) / sum(shown_q) * 100)
)

# --- Missingness: no demographic record vs item non-response ---
age_cols    <- c("Age21_24", "Age25_29", "Age30_34", "Age35_39", "Age40_44", "Age45_49",
                 "Age50_54", "Age55_59", "Age60_64", "Age65_69", "Age70_74", "Age75_79",
                 "Age80_84", "Age85Older")
income_cols <- num_cols[grepl("^Income", num_cols)]
miss_row <- function(label, ans, refused) {
  a <- tot(ans); r <- tot(refused)
  tibble(variable = label, encounters = N_enc, no_record = N_enc - N_rec,
         declined_item = r, hidden_or_blank = N_rec - a - r, respondents = a,
         missing_n = N_enc - a, missing_pct = (N_enc - a) / N_enc * 100)
}
ops_missing <- bind_rows(
  miss_row("Age", age_cols, "NoAgeAnswer"),
  miss_row("Sex", c("Female", "Male"), "SexNoAnswer"),
  miss_row("Residence", c(county_cols, "OtherInsideUS", "OutsideUS"), "NoAnswerForCounty"),
  miss_row("Household income", income_cols, "NoAnswerForIncome")
)
no_record_q <- (clients - rec_q) / clients * 100

# --- Service, safety, denials (repeats script 02) ---
den_cols <- num_cols[grepl("^DeniedDueTo", num_cols)]
ops_service <- tibble(
  quantity = c("Client-quarter encounters", "Individual administration sessions",
               "Group administration sessions",
               "Adverse behavioral reactions", "Severe adverse behavioral reactions",
               "Adverse medical reactions", "Severe adverse medical reactions",
               "Reactions during sessions, total", "Post-session reactions",
               "Denials, total", "Denials, sum of reasons",
               "Average client uses, client-weighted mean"),
  value = c(N_enc, tot("IndividualAdministrationSessions"), tot("GroupAdministrationSessions"),
            tot("AdverseBehavioralReactions"), tot("SevereBehavioralReactions"),
            tot("AdverseMedicalReactions"), tot("SevereMedicalReactions"),
            tot(c("AdverseBehavioralReactions", "SevereBehavioralReactions",
                  "AdverseMedicalReactions", "SevereMedicalReactions")),
            tot("PostSessionReactions"),
            tot("DeniedPsilocybinServicesTotal"), tot(den_cols),
            sum(clients * val$AverageClientUses) / N_enc)
)
ops_denials_q <- tibble(quarter = ops_all$quarter, total = val$DeniedPsilocybinServicesTotal,
                        sum_of_reasons = perq(den_cols)) %>%
  bind_cols(val[, den_cols])
ops_uses_q <- tibble(quarter = ops_all$quarter, clients = clients,
                     average_client_uses = val$AverageClientUses)

# --- Reasons for use (denominator: respondents to the sex item) ---
vr_cols <- num_cols[grepl("^VisitReason", num_cols)]
ops_reasons <- tibble(column = vr_cols, n = map_dbl(vr_cols, tot),
                      quarters_hidden = map_dbl(vr_cols, nhid)) %>%
  mutate(pct = n / N_sexresp * 100) %>% arrange(desc(n))

# =====================================================================
# PART 3. NSDUH age-standardized to the OPS age distribution
# =====================================================================
ops_p5 <- setNames(ops_age5$n / sum(ops_age5$n), ops_age5$category)
ops_p4 <- c(ops_p5[1:3], "50+" = sum(ops_p5[4:5]))
ix <- which(d$psil21)

std_weights <- function(band_var, target) {
  f <- as.formula(paste0("~", band_var))
  m <- svymean(f, subset(des, psil21))
  cur <- setNames(as.numeric(coef(m)), gsub(band_var, "", names(coef(m))))
  ratio <- target / cur[names(target)]
  w <- d$ANALWT2_C
  w[ix] <- w[ix] * ratio[as.character(d[[band_var]][ix])]
  list(w = w, ratio = ratio)
}
s4 <- std_weights("age_r1_4", ops_p4); d$w_std4 <- s4$w
s5 <- std_weights("age_r1", ops_p5);   d$w_std5 <- s5$w
kish <- function(w) sum(w)^2 / sum(w^2)

nsduh_std4 <- both("psil21", "w_std4")
nsduh_std5 <- both("psil21", "w_std5")

fmt <- function(x) sprintf("%.1f (%.1f-%.1f)", x$pct, x$lo, x$hi)
nsduh_table <- nsduh_21 %>%
  transmute(variable, category, n_21 = n, unweighted_21 = round(unweighted_pct, 1),
            weighted_21 = fmt(nsduh_21)) %>%
  left_join(nsduh_18 %>% transmute(variable, category, n_18 = n,
                                   unweighted_18 = round(unweighted_pct, 1),
                                   weighted_18 = fmt(nsduh_18)),
            by = c("variable", "category")) %>%
  left_join(nsduh_std4 %>% transmute(variable, category, std4_21 = fmt(nsduh_std4)),
            by = c("variable", "category")) %>%
  left_join(nsduh_std5 %>% transmute(variable, category, std5_21 = fmt(nsduh_std5)),
            by = c("variable", "category"))

# =====================================================================
# PART 4. Tests: OPS counts against NSDUH 21+ weighted proportions
# (same tests as script 07; repeated here to write r1_tests.csv)
# =====================================================================
gof <- function(label, ops_n, ns_pct) {
  t <- chisq.test(ops_n, p = ns_pct / sum(ns_pct))
  tibble(variable = label, chi_square = unname(t$statistic), df = unname(t$parameter),
         p = t$p.value, ops_total = sum(ops_n))
}
ns_age <- nsduh_21 %>% filter(variable == "age_r1")
ns_sex <- nsduh_21 %>% filter(variable == "sex")
tests <- bind_rows(
  gof("Age (5 shared bands)", ops_age5$n, ns_age$pct[match(ops_age5$category, ns_age$category)]),
  gof("Sex", ops_sex2$n, ns_sex$pct[match(ops_sex2$category, ns_sex$category)])
)
# No test for race and ethnicity: the OPS item is "alone or in combination", the NSDUH
# categories are mutually exclusive, and OPS small cells are hidden.

# =====================================================================
# PART 5. Print and save
# =====================================================================
options(width = 220, pillar.sigfig = 4)
cat("\n=== NSDUH: past-year psilocybin use, 21+ (main analysis) and 18+ (first submission) ===\n")
print(as.data.frame(nsduh_table), row.names = FALSE)
cat(sprintf("\nStandardization weight ratios, 4 bands: %s\n",
            paste(names(s4$ratio), round(s4$ratio, 2), collapse = "; ")))
cat(sprintf("Standardization weight ratios, 5 bands: %s\n",
            paste(names(s5$ratio), round(s5$ratio, 2), collapse = "; ")))
cat(sprintf("Kish effective n, 21+: survey weights %.0f; 4 bands %.0f; 5 bands %.0f\n",
            kish(d$ANALWT2_C[ix]), kish(d$w_std4[ix]), kish(d$w_std5[ix])))
cat("Unweighted n by age band, 21+:\n"); print(table(droplevels(d$age_r1[ix])))

cat("\n=== OPS age and sex ===\n"); print(as.data.frame(ops_age_sex))
cat("\n=== Tests ===\n"); print(as.data.frame(tests))
cat(sprintf("\n=== OPS race and ethnicity, check-all item (denominator %s) ===\n",
            format(N_sexresp, big.mark = ",")))
print(as.data.frame(ops_race)); print(as.data.frame(ops_race_sub))
cat(sprintf("Declined: %s; don't know (shown): %s; primary-identity 'not applicable': %s\n",
            race_refused, race_dontknow, primary_na))
cat("\n=== OPS residence ===\n"); print(as.data.frame(ops_residence))
cat("\n=== OPS missingness ===\n"); print(as.data.frame(ops_missing))
cat(sprintf("Encounters with a demographic record (proxy): %s of %s; no record: %s (%.1f%%); by quarter: %s\n",
            N_rec, N_enc, N_enc - N_rec, (N_enc - N_rec) / N_enc * 100,
            paste(sprintf("%.1f%%", no_record_q), collapse = ", ")))
cat("\n=== OPS service and safety ===\n"); print(as.data.frame(ops_service))
print(as.data.frame(ops_denials_q)); print(as.data.frame(ops_uses_q))
cat("\n=== OPS reasons for use ===\n"); print(as.data.frame(ops_reasons), row.names = FALSE)

write_csv(nsduh_table,   file.path(out_dir, "r1_nsduh_21plus.csv"))
write_csv(ops_age_sex,   file.path(out_dir, "r1_ops_age_sex.csv"))
write_csv(tests,         file.path(out_dir, "r1_tests.csv"))
write_csv(ops_race,      file.path(out_dir, "r1_ops_race_groups.csv"))
write_csv(ops_race_sub,  file.path(out_dir, "r1_ops_race_subcategories.csv"))
write_csv(ops_residence, file.path(out_dir, "r1_ops_residence.csv"))
write_csv(ops_missing,   file.path(out_dir, "r1_ops_missingness.csv"))
write_csv(ops_service,   file.path(out_dir, "r1_ops_service_safety.csv"))
write_csv(ops_denials_q, file.path(out_dir, "r1_ops_denials_by_quarter.csv"))
write_csv(ops_reasons,   file.path(out_dir, "r1_ops_reasons.csv"))
cat("\nSaved r1_*.csv to output/tables/\n")
