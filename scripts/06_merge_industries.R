# ============================================================
# 06 - MERGE BEA CENTRALITY ONTO PANEL
# ============================================================

source("scripts/00_setup.R")

panel_base   <- read_csv("clean_data/final_panel_base.csv",        show_col_types = FALSE)
naics_lookup <- read_csv("clean_data/naics3_bea_lookup.csv",       show_col_types = FALSE)
centrality   <- read_csv("clean_data/industry_centrality.csv",     show_col_types = FALSE)

# 1. Prepare centrality file
centrality_clean <- centrality %>%
  select(
    industry_code,
    eigenvector_centrality,
    eigenvector_centrality_down,
    eigenvector_centrality_up,
    eigenvector_centrality_2022,
    eigenvector_centrality_down_2022,
    eigenvector_centrality_up_2022,
    industry_desc
  ) %>%
  distinct(industry_code, .keep_all = TRUE)

# 2. NAICS3 -> BEA
comp_with_bea <- panel_base %>%
  left_join(naics_lookup, by = "naics3") %>%
  filter(!is.na(industry_code))

# 3. Merge centrality
final_panel <- comp_with_bea %>%
  left_join(centrality_clean, by = "industry_code") %>%
  rename(
    centrality           = eigenvector_centrality,
    centrality_down      = eigenvector_centrality_down,
    centrality_up        = eigenvector_centrality_up,
    centrality_2022      = eigenvector_centrality_2022,
    centrality_down_2022 = eigenvector_centrality_down_2022,
    centrality_up_2022   = eigenvector_centrality_up_2022
  )

# 4. Diagnostics
cat("\nMerge diagnostics:\n")
cat("Panel rows before BEA match :", nrow(panel_base), "\n")
cat("Panel rows after  BEA match :", nrow(comp_with_bea), "\n")
cat("Final panel rows            :", nrow(final_panel), "\n")

for (v in c("centrality", "centrality_down", "centrality_up",
            "centrality_2022", "centrality_down_2022", "centrality_up_2022")) {
  cat(sprintf("Missing %-22s : %d\n", v, sum(is.na(final_panel[[v]]))))
}

cat("\nSummary - centrality (2017 undirected):\n")
print(summary(final_panel$centrality))
cat("\nSummary - centrality_down (2017 downstream):\n")
print(summary(final_panel$centrality_down))
cat("\nSummary - centrality_up (2017 upstream):\n")
print(summary(final_panel$centrality_up))

# 5. Save
write_csv(final_panel, "clean_data/final_panel_with_centrality.csv")
cat("\nSaved: clean_data/final_panel_with_centrality.csv\n")
