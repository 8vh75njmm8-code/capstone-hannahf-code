# ============================================================
# 04 - BUILD PANEL BASE
# ============================================================
# dcs is time-varying: dcs_it = 1 if firm i is on the CII list
# AND fyear >= ipo_year. dcs_ever (firm-constant) is retained for
# PSM matching in script 07. Firms with no ipo_year default to
# dcs = 1 for all observed years.
# ============================================================

source("scripts/00_setup.R")

comp_clean <- read_csv("clean_data/compustat_clean.csv", show_col_types = FALSE)
dcs_clean  <- read_csv("clean_data/dcs_clean.csv",       show_col_types = FALSE)

# 1. Attach CII info to Compustat (firm-constant fields)
panel_base <- comp_clean %>%
  left_join(
    dcs_clean %>% select(ticker, dcs_ever, ipo_year),
    by = c("tic" = "ticker")
  ) %>%
  mutate(dcs_ever = if_else(is.na(dcs_ever), 0L, as.integer(dcs_ever)))

# 2. Build time-varying dcs
#    - Non-CII firms: dcs = 0 always
#    - CII firms with known ipo_year: dcs = 1 from ipo_year onwards
#    - CII firms with unknown ipo_year: dcs = 1 for all observed years
#      (fallback; flagged below)
panel_base <- panel_base %>%
  mutate(
    dcs = case_when(
      dcs_ever == 0                          ~ 0L,
      dcs_ever == 1 & is.na(ipo_year)        ~ 1L,
      dcs_ever == 1 & fyear >= ipo_year      ~ 1L,
      dcs_ever == 1 & fyear <  ipo_year      ~ 0L,
      TRUE                                   ~ 0L
    ),
    post_ipo = case_when(
      dcs_ever == 0                          ~ 1L,   # not at issue, keep all
      dcs_ever == 1 & is.na(ipo_year)        ~ 1L,   # cannot test; keep
      dcs_ever == 1 & fyear >= ipo_year      ~ 1L,
      TRUE                                   ~ 0L
    )
  ) %>%
  arrange(gvkey, fyear) %>%
  filter(
    !is.na(rd_intensity),
    !is.na(size),
    !is.na(leverage),
    !is.na(profitability)
  )

# 3. Diagnostics
cat("Panel rows:", nrow(panel_base), "\n")
cat("Unique firms:", length(unique(panel_base$gvkey)), "\n\n")

cat("CII firms in the panel (dcs_ever):\n")
print(panel_base %>% distinct(gvkey, dcs_ever) %>% count(dcs_ever))

cat("\nCII firms with missing ipo_year (fallback to always-on):\n")
n_missing_ipo <- panel_base %>%
  filter(dcs_ever == 1, is.na(ipo_year)) %>%
  distinct(gvkey) %>% nrow()
n_total_cii   <- panel_base %>%
  filter(dcs_ever == 1) %>% distinct(gvkey) %>% nrow()
cat(sprintf("  %d / %d (%.1f%%)\n",
            n_missing_ipo, n_total_cii,
            100 * n_missing_ipo / max(n_total_cii, 1)))

cat("\nFirm-year dcs distribution (time-varying):\n")
print(table(panel_base$dcs))

cat("\nFirm-year dcs distribution (time-invariant, dcs_ever):\n")
print(table(panel_base$dcs_ever))

cat("\nPre-IPO firm-years among CII firms (will be dropped in post-IPO robustness):\n")
print(panel_base %>% filter(dcs_ever == 1, post_ipo == 0) %>% nrow())

write_csv(panel_base, "clean_data/final_panel_base.csv")
