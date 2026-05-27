# ============================================================
# 02 - CII DUAL-CLASS CLEAN
# ============================================================
# NOTE: The CII list has no sunset/unification date column, so dcs
# can only be coded 0 before ipo_year; mid-sample unifications are
# undetectable and treated as a data limitation.
# ============================================================

source("scripts/00_setup.R")

dcs <- read_excel("raw_data/dualclass.xlsx")

# Inspect the raw structure once so we know what we have
cat("CII raw columns:\n")
print(names(dcs))
cat("CII raw rows:", nrow(dcs), "\n")

dcs_clean <- dcs %>%
  rename(
    company_name      = `Company Name`,
    ticker            = `Primary Ticker`,
    voting_structure  = `Unequal Voting Structure`,
    ipo_year_raw      = IPO
  ) %>%
  mutate(
    ticker   = toupper(trimws(ticker)),
    # Defensive: pull a 4-digit year out of whatever is in ipo_year_raw
    ipo_year = as.integer(stringr::str_extract(as.character(ipo_year_raw), "\\d{4}")),
    dcs_ever = 1L
  ) %>%
  filter(!is.na(ticker) & ticker != "") %>%
  distinct(ticker, .keep_all = TRUE)

cat("\nCII cleaned rows:", nrow(dcs_clean), "\n")
cat("Firms with usable ipo_year:",
    sum(!is.na(dcs_clean$ipo_year)), "/", nrow(dcs_clean), "\n")
cat("ipo_year range:",
    range(dcs_clean$ipo_year, na.rm = TRUE), "\n")

write_csv(dcs_clean, "clean_data/dcs_clean.csv")
