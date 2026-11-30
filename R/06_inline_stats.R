# 06_inline_stats.R — All in-text statistics for the manuscript
source(here::here("R", "00_packages.R"))

load(here::here("output", "nsduh_processed.RData"))
load(here::here("output", "ops_processed.RData"))
load(here::here("output", "harmonized.RData"))

cat("============================================================\n")
cat("  IN-TEXT STATISTICS FOR THE MANUSCRIPT\n")
cat("============================================================\n\n")

# --- Sample sizes ---
cat("--- SAMPLE SIZES ---\n")
cat(sprintf("NSDUH adults aged 21 or older (unweighted): %s\n",
            format(nrow(nsduh_svy$variables), big.mark = ",")))
cat(sprintf("NSDUH past-year psilocybin users aged 21 or older (unweighted n): %s\n",
            format(nrow(psil_svy$variables), big.mark = ",")))
cat(sprintf("NSDUH past-year psilocybin users aged 21 or older (weighted N): %s\n",
            format(round(total_weighted_N), big.mark = ",")))
cat(sprintf("OPS client-quarter encounters: %s\n",
            format(service_summary$total_clients, big.mark = ",")))
cat(sprintf("OPS total sessions: %s (individual: %s, group: %s)\n",
            format(service_summary$total_sessions, big.mark = ","),
            format(service_summary$total_individual, big.mark = ","),
            format(service_summary$total_group, big.mark = ",")))

# --- OPS demographic records ---
# All answers to the sex item (including "no answer") are the proxy for an
# encounter with a demographic record. See 08_sensitivity.R for the split of
# missingness into "no demographic record" and item non-response.
ops_sex_total <- ops_sex %>% summarise(total = sum(n)) %>% pull(total)
cat(sprintf("\nOPS encounters with a demographic record (sex proxy): %s of %s (%.1f%% with no record)\n",
            format(ops_sex_total, big.mark = ","),
            format(service_summary$total_clients, big.mark = ","),
            (1 - ops_sex_total / service_summary$total_clients) * 100))

# --- Safety ---
# Post-session reactions are a separate category, not part of the total.
cat("\n--- SAFETY ---\n")
cat(sprintf("Reactions during sessions, total: %d (of %s encounters = %.2f%%)\n",
            service_summary$total_adverse,
            format(service_summary$total_clients, big.mark = ","),
            service_summary$total_adverse / service_summary$total_clients * 100))
cat(sprintf("  Adverse behavioral: %d\n", service_summary$adverse_behavioral))
cat(sprintf("  Severe behavioral: %d\n", service_summary$severe_behavioral))
cat(sprintf("  Adverse medical: %d\n", service_summary$adverse_medical))
cat(sprintf("  Severe medical: %d\n", service_summary$severe_medical))
cat(sprintf("Post-session reactions: %d\n", service_summary$post_session))

# --- Denials (counts only) ---
cat(sprintf("Denials, total: %d\n", service_summary$total_denials))
cat(sprintf("  %s: %d\n", denial_summary$label, denial_summary$n), sep = "")

# --- Geography ---
# County counts are hidden in most Oregon counties, so the Oregon count and
# share are lower bounds.
cat("\n--- OPS GEOGRAPHY ---\n")
geo_data <- ops_geo %>% filter(!grepl("NoAnswer", column))
oregon_n <- geo_data %>%
  filter(!column %in% c("OtherInsideUS", "OutsideUS")) %>%
  summarise(n = sum(n, na.rm = TRUE)) %>% pull(n)
other_us <- geo_data %>% filter(column == "OtherInsideUS") %>% pull(n)
outside  <- geo_data %>% filter(column == "OutsideUS") %>% pull(n)
geo_denom <- oregon_n + other_us + outside

cat(sprintf("Oregon residents (lower bound): %s (%.1f%%)\n",
            format(oregon_n, big.mark = ","), oregon_n / geo_denom * 100))
cat(sprintf("Other US states: %s (%.1f%%)\n",
            format(other_us, big.mark = ","), other_us / geo_denom * 100))
cat(sprintf("International: %s (%.1f%%)\n",
            format(outside, big.mark = ","), outside / geo_denom * 100))
cat(sprintf("Geography denominator: %s\n", format(geo_denom, big.mark = ",")))

# --- Language ---
cat("\n--- OPS LANGUAGE ---\n")
english_spoken <- ops_language %>% filter(column == "SpokenEnglish") %>% pull(n)
lang_total <- ops_language %>% summarise(total = sum(n, na.rm = TRUE)) %>% pull(total)
cat(sprintf("Spoken English: %s of %s (%.1f%%)\n",
            format(english_spoken, big.mark = ","),
            format(lang_total, big.mark = ","),
            english_spoken / lang_total * 100))

# --- Sexual orientation ---
cat("\n--- OPS SEXUAL ORIENTATION ---\n")
non_hetero <- ops_orientation %>%
  filter(!grepl("Straight|NoAnswer|DontKnow|DontUnderstand", column)) %>%
  summarise(n = sum(n, na.rm = TRUE)) %>% pull(n)
so_denom <- ops_orientation %>%
  filter(!grepl("NoAnswer|DontKnow|DontUnderstand", column)) %>%
  summarise(n = sum(n, na.rm = TRUE)) %>% pull(n)
cat(sprintf("Non-heterosexual: %s of %s (%.1f%%)\n",
            format(non_hetero, big.mark = ","),
            format(so_denom, big.mark = ","),
            non_hetero / so_denom * 100))

# --- Race and ethnicity (OPS "check all that apply" item) ---
# Identity selected alone or in combination, so the rows are not mutually
# exclusive. Denominator: respondents to the sex item (Female + Male).
cat("\n--- OPS RACE AND ETHNICITY (alone or in combination) ---\n")
ops_race_sub %>%
  arrange(desc(n_shown)) %>%
  mutate(name = gsub("([a-z])([A-Z])", "\\1 \\2", column),
         name = if_else(column == "OtherHispanic", "Other Hispanic or Latino", name),
         label = sprintf("%s: %s (%.1f%%)%s", name,
                         format(n_shown, big.mark = ",", trim = TRUE), pct,
                         if_else(quarters_hidden > 0,
                                 sprintf(", lower bound (quarters hidden: %d)",
                                         quarters_hidden), ""))) %>%
  pull(label) %>%
  cat(sep = "\n")

# --- NSDUH MH/SUD burden ---
cat("\n--- NSDUH MH/SUD BURDEN (psilocybin users) ---\n")
if (nrow(nsduh_mh) > 0) {
  mh_yes <- nsduh_mh %>%
    filter(category == "Yes") %>%
    mutate(label = sprintf("%s: %.1f%% (SE %.1f)", variable, weighted_pct, se))
  cat(paste(mh_yes$label, collapse = "\n"), "\n")
}

# --- Key comparison highlights (age and sex) ---
cat("\n--- KEY COMPARISONS ---\n")
comp_wide <- comparison %>%
  select(source, variable, category, pct) %>%
  pivot_wider(names_from = source, values_from = pct,
              names_prefix = "pct_")

comp_wide %>%
  filter(!is.na(pct_NSDUH) & !is.na(pct_OPS)) %>%
  mutate(
    diff = pct_OPS - pct_NSDUH,
    label = sprintf("%-6s %-8s: NSDUH %.1f%% vs OPS %.1f%% (diff %+.1f pp)",
                    variable, category, pct_NSDUH, pct_OPS, diff)
  ) %>%
  pull(label) %>%
  cat(sep = "\n")

# Counts for OPS female and for OPS aged 35 or older
ops_female <- ops_sex_harmonized %>% filter(category == "Female")
cat(sprintf("\nOPS female: %.1f%% (%s of %s)\n", ops_female$pct,
            format(ops_female$n, big.mark = ","),
            format(sum(ops_sex_harmonized$n), big.mark = ",")))
ops_35plus <- ops_age_harmonized %>%
  filter(category %in% c("35-49", "50-64", "65+")) %>%
  summarise(n = sum(n)) %>% pull(n)
cat(sprintf("OPS aged 35 or older: %s of %s (%.1f%%)\n",
            format(ops_35plus, big.mark = ","),
            format(sum(ops_age_harmonized$n), big.mark = ","),
            ops_35plus / sum(ops_age_harmonized$n) * 100))

cat("\n\n=== DONE ===\n")
