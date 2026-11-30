# Oregon Psilocybin Services vs National Psilocybin Use (NSDUH 2024)

Descriptive comparison of demographic characteristics between adults aged 21 or older reporting past-year psilocybin use in a nationally representative survey and clients accessing Oregon's legal psilocybin program.

## Data Sources

- **NSDUH 2024**: National Survey on Drug Use and Health, 2024 Public Use File. The analysis uses adults aged 21 or older, the minimum age for OPS clients (n = 42,275; 1,598 reporting past-year psilocybin use). First NSDUH cycle with psilocybin-specific items. Available from [SAMHSA](https://www.samhsa.gov/data/data-we-collect/nsduh-national-survey-drug-use-and-health/datafiles/2024).

- **Oregon Psilocybin Services (OPS) 2025**: Aggregate quarterly demographic, visit reason, and safety data reported by licensed service centers under Senate Bill 303 (ORS 475A.372). January through December 2025; 5,935 client-quarter encounters. Available from the [OHA Data Dashboard](https://www.oregon.gov/oha/ph/preventionwellness/pages/psilocybin-data-dashboard.aspx).

## Analysis Pipeline

Scripts in `R/` are numbered and should be run sequentially:

| Script | Description |
|--------|-------------|
| `00_packages.R` | Load dependencies (survey, tidyverse, srvyr, here, scales) |
| `01_nsduh_setup.R` | Load NSDUH data, define survey design, restrict to adults aged 21 or older, compute weighted percentages and unweighted counts for adults reporting past-year psilocybin use |
| `02_ops_clean.R` | Read and stack four OPS quarterly CSVs, flag and replace hidden values, compute respondent-denominator percentages, summarize race and ethnicity from the "check all that apply" item, extract service and safety data (Table 2) |
| `03_harmonize.R` | Align age, sex, and income categories across sources |
| `04_table.R` | Generate demographic comparison table (Table 1) |
| `05_figure.R` | Generate visit reason bar chart (Figure 1) |
| `06_inline_stats.R` | Compute all supplementary statistics (geography, safety, LGBQ+, race and ethnicity, clinical profile) |
| `07_statistical_tests.R` | Chi-square goodness-of-fit tests comparing OPS demographic distributions to NSDUH survey-weighted proportions (sex and age) |
| `08_sensitivity.R` | Sensitivity analyses: weighted against unweighted NSDUH estimates, NSDUH estimates standardized to the OPS age distribution, OPS missingness, OPS residence; race and ethnicity tables. Writes `output/tables/r1_*.csv` |

## Key Methodological Notes

- NSDUH estimates use survey weights (`svydesign` with VEREP, VESTR_C, ANALWT2_C). The design is built on all adults and then subset to adults aged 21 or older
- Age uses five bands shared by both sources: 21-29, 30-34, 35-49, 50-64, and 65+ (NSDUH `AGE3` codes 5 to 7, 8, 9, 10, and 11; OPS age columns `Age21_24` through `Age85Older`, summed within each band)
- OPS data are aggregate counts; individual records are not available and clients are not deduplicated across quarters
- OPS cells coded `-99` are hidden. The Oregon Health Authority hides counts under 12 and hides further cells so that hidden values cannot be back-calculated. The scripts treat hidden cells as missing, so every OPS count that includes a hidden quarter is a lower bound
- Approximately 35% of OPS encounters have no demographic record due to client opt-out or service center reporting noncompliance; item non-response adds to this (see `08_sensitivity.R`)
- OPS percentages use respondent denominators, not total encounters
- Income brackets differ between sources and are presented separately
- OPS race and ethnicity comes from the Oregon REALD "check all that apply" item, which counts each identity selected alone or in combination. The categories are not mutually exclusive, so they are shown beside the mutually exclusive NSDUH categories and are not matched to them. Percentages use the number of respondents to the sex item (Female + Male = 3,447) as the denominator. The `PrimaryIdentity*` columns are not used: they hold a follow-up question for clients who checked more than one category
- Chi-square goodness-of-fit tests are run for sex and age only; there is no test for race and ethnicity
- OPS service denials are reported as counts only, and post-session reactions are a separate category from the four reaction types recorded during sessions

## Requirements

- R (>= 4.4)
- Packages: survey, tidyverse, srvyr, here, scales, readr
