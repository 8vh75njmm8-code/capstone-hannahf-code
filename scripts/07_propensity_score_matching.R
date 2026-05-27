# ============================================================
# 07 - PROPENSITY SCORE MATCHING
# ============================================================

source("scripts/00_setup.R")

panel <- read_csv("clean_data/final_panel_with_centrality.csv", show_col_types = FALSE)

# Firm-level averages used for matching.
# Covariates span the full sample window, so the matched sample is
# observably comparable in the cross-section, not a causal design.
psm_firm <- panel %>%
  group_by(gvkey) %>%
  summarise(
    dcs_ever      = first(dcs_ever),         # firm-constant treatment for matching
    size          = mean(size,          na.rm = TRUE),
    leverage      = mean(leverage,      na.rm = TRUE),
    profitability = mean(profitability, na.rm = TRUE),
    industry_code = first(industry_code),
    .groups = "drop"
  ) %>%
  filter(
    !is.na(size), !is.na(leverage),
    !is.na(profitability), !is.na(industry_code)
  )

cat("PSM input firms:", nrow(psm_firm), "\n")
cat("  dcs_ever = 1 :", sum(psm_firm$dcs_ever == 1), "\n")
cat("  dcs_ever = 0 :", sum(psm_firm$dcs_ever == 0), "\n")

# Run matching
psm_model <- matchit(
  dcs_ever ~ size + leverage + profitability + factor(industry_code),
  data    = psm_firm,
  method  = "nearest",
  ratio   = 1
)

matched_firms <- match.data(psm_model)

cat("\nMatched firms:", nrow(matched_firms), "\n")
cat("  dcs_ever = 1 :", sum(matched_firms$dcs_ever == 1), "\n")
cat("  dcs_ever = 0 :", sum(matched_firms$dcs_ever == 0), "\n")

# Carry matched firms back to the firm-year panel.
matched_panel_current <- panel %>%
  semi_join(matched_firms %>% select(gvkey), by = "gvkey")

cat("\nMatched firm-year panel rows:", nrow(matched_panel_current), "\n")

write_csv(matched_firms,         "clean_data/matched_firms.csv")
write_csv(matched_panel_current, "clean_data/matched_panel_current.csv")

# Save the psm_model object so script 08_tables_figures.R can build
# the balance (love) plot from it.
saveRDS(psm_model, "clean_data/psm_model.rds")
