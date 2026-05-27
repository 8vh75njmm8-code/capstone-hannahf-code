# ============================================================
# 01 - COMPUSTAT CLEAN
# ============================================================

source("scripts/00_setup.R")

comp <- read_csv("raw_data/compustat.csv")

cat("Starting rows:", nrow(comp), "\n")

comp_clean <- comp %>%
  filter(fic == "USA") %>%
  mutate(
    sic   = as.numeric(sic),
    naics = as.character(naics),
    fyear = as.integer(fyear)
  ) %>%
  # Sample period: 2008-2022
  filter(fyear >= 2008 & fyear <= 2022) %>%
  # Exclude financial firms (SIC 6000-6999)
  filter(!(sic >= 6000 & sic <= 6999)) %>%
  # Need positive total assets for scaling
  filter(!is.na(at) & at > 1) %>%
  mutate(
    xrd          = if_else(is.na(xrd), 0, xrd),
    xrd          = if_else(xrd < 0, 0, xrd),
    rd_intensity = xrd / at
  ) %>%
  filter(rd_intensity <= 1) %>%
  mutate(
    size          = log(at),
    leverage      = (coalesce(dltt, 0) + coalesce(dlc, 0)) / at,
    profitability = ni / at,
    leverage      = pmin(pmax(leverage, 0), 1),
    profitability = pmin(pmax(profitability, -1), 1),
    naics3        = substr(naics, 1, 3)
  )

cat("Rows after cleaning:", nrow(comp_clean), "\n")
cat("Year range:", range(comp_clean$fyear, na.rm = TRUE), "\n")
cat("Unique firms (gvkey):", length(unique(comp_clean$gvkey)), "\n")

write_csv(comp_clean, "clean_data/compustat_clean.csv")
