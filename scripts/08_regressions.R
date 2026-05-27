# ============================================================
# 08 - REGRESSIONS
# ============================================================

source("scripts/00_setup.R")
dir.create("clean_data/models", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------
# 1. Load matched panel
# ------------------------------------------------------------
df <- read_csv("clean_data/matched_panel_current.csv", show_col_types = FALSE)

# Standardise centrality column names
rename_if_present <- function(d, from, to) {
  if (from %in% names(d) && !(to %in% names(d))) {
    d <- d %>% rename(!!to := !!from)
  }
  d
}
df <- df %>%
  rename_if_present("eigenvector_centrality",           "centrality") %>%
  rename_if_present("eigenvector_centrality_down",      "centrality_down") %>%
  rename_if_present("eigenvector_centrality_up",        "centrality_up") %>%
  rename_if_present("eigenvector_centrality_2022",      "centrality_2022") %>%
  rename_if_present("eigenvector_centrality_down_2022", "centrality_down_2022") %>%
  rename_if_present("eigenvector_centrality_up_2022",   "centrality_up_2022")

# Factorise
df <- df %>%
  mutate(
    fyear         = as.factor(fyear),
    industry_code = as.factor(industry_code),
    gvkey         = as.factor(gvkey)
  )

required_cols <- c(
  "rd_intensity", "dcs", "dcs_ever", "post_ipo",
  "centrality", "centrality_down", "centrality_up", "centrality_2022",
  "size", "leverage", "profitability", "industry_code", "fyear", "gvkey"
)
missing <- setdiff(required_cols, names(df))
if (length(missing)) {
  stop("Missing required columns in matched panel: ",
       paste(missing, collapse = ", "))
}

# ------------------------------------------------------------
# 2. Derived variables
# ------------------------------------------------------------
df <- df %>%
  mutate(
    log_rd_intensity = log1p(rd_intensity),
    centrality_c     = centrality - mean(centrality, na.rm = TRUE)   # mean-centered
  )

cat("\nSample summary:\n")
cat("  firm-year obs :", nrow(df), "\n")
cat("  unique firms  :", length(unique(df$gvkey)), "\n")
cat("  year range    :", range(as.numeric(as.character(df$fyear))), "\n")
cat("  dcs == 1 obs  :", sum(df$dcs == 1), "\n")
cat("  post_ipo obs  :", sum(df$post_ipo == 1), "\n")
cat("  mean centrality (used for centering):",
    round(mean(df$centrality, na.rm = TRUE), 3), "\n")

# Discretise centrality into terciles (industry-level) for grouped spec
industry_groups_2017 <- df %>%
  distinct(industry_code, centrality) %>%
  mutate(
    centrality_group = ntile(centrality, 3),
    centrality_group = case_when(
      centrality_group == 1 ~ "Low centrality",
      centrality_group == 2 ~ "Medium centrality",
      centrality_group == 3 ~ "High centrality"
    ),
    centrality_group = factor(
      centrality_group,
      levels = c("Low centrality", "Medium centrality", "High centrality")
    )
  )
df <- df %>%
  left_join(industry_groups_2017, by = c("industry_code", "centrality"))

industry_groups_2022 <- df %>%
  distinct(industry_code, centrality_2022) %>%
  mutate(
    centrality_group_2022 = ntile(centrality_2022, 3),
    centrality_group_2022 = case_when(
      centrality_group_2022 == 1 ~ "Low centrality",
      centrality_group_2022 == 2 ~ "Medium centrality",
      centrality_group_2022 == 3 ~ "High centrality"
    ),
    centrality_group_2022 = factor(
      centrality_group_2022,
      levels = c("Low centrality", "Medium centrality", "High centrality")
    )
  )
df <- df %>%
  left_join(industry_groups_2022, by = c("industry_code", "centrality_2022"))

# ------------------------------------------------------------
# 3. MAIN SPECIFICATION (FE) — three vcov flavors
# centrality main effect is absorbed by industry FE
# ------------------------------------------------------------
make_main <- function(formula, data, vcov_spec) {
  feols(formula, data = data, vcov = vcov_spec)
}

base_formula     <- rd_intensity     ~ dcs + dcs:centrality + size + leverage + profitability |
  industry_code + fyear
base_formula_log <- log_rd_intensity ~ dcs + dcs:centrality + size + leverage + profitability |
  industry_code + fyear

# Three SE flavors
m_main_het   <- make_main(base_formula, df, vcov = "hetero")
m_main_frm   <- make_main(base_formula, df, vcov = ~ gvkey)
m_main_2way  <- make_main(base_formula, df, vcov = ~ gvkey + industry_code)

# Log version with firm-clustered SE (the default we'll report)
m_log_frm    <- make_main(base_formula_log, df, vcov = ~ gvkey)

cat("\n=== Main spec, hetero SE ===\n");     print(summary(m_main_het))
cat("\n=== Main spec, firm-clustered SE ===\n"); print(summary(m_main_frm))
cat("\n=== Main spec, two-way clustered SE ===\n"); print(summary(m_main_2way))
cat("\n=== Log spec, firm-clustered SE ===\n");    print(summary(m_log_frm))

# ------------------------------------------------------------
# 4. MEAN-CENTERED CENTRALITY
# `dcs` coefficient = dual-class difference at sample mean of centrality
# ------------------------------------------------------------
m_centered_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality_c + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
cat("\n=== Main spec, mean-centered centrality, firm-clustered SE ===\n")
print(summary(m_centered_frm))

# ------------------------------------------------------------
# 5. INDUSTRY x YEAR FE ROBUSTNESS
# ------------------------------------------------------------
m_indyr_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality + size + leverage + profitability |
    industry_code^fyear,
  data = df, vcov = ~ gvkey
)
cat("\n=== Industry-by-year FE, firm-clustered SE ===\n")
print(summary(m_indyr_frm))

# ------------------------------------------------------------
# 6. POST-IPO SUBSAMPLE
# ------------------------------------------------------------
df_post <- df %>% filter(post_ipo == 1)
cat("\nPost-IPO subsample size:", nrow(df_post),
    " (full sample:", nrow(df), ")\n")

m_post_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality + size + leverage + profitability |
    industry_code + fyear,
  data = df_post, vcov = ~ gvkey
)
cat("\n=== Post-IPO subsample, firm-clustered SE ===\n")
print(summary(m_post_frm))

# ------------------------------------------------------------
# 7. DIRECTED CENTRALITY ROBUSTNESS
# ------------------------------------------------------------
m_down_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality_down + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
m_up_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality_up   + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
# Both directions in one model (orthogonalises the two channels)
m_both_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality_down + dcs:centrality_up +
                 size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
cat("\n=== Downstream centrality, firm-clustered SE ===\n"); print(summary(m_down_frm))
cat("\n=== Upstream centrality, firm-clustered SE   ===\n"); print(summary(m_up_frm))
cat("\n=== Both directions jointly, firm-clustered SE ===\n"); print(summary(m_both_frm))

# ------------------------------------------------------------
# 8. 2022 CENTRALITY SENSITIVITY (firm-clustered SE)
# ------------------------------------------------------------
m_main_2022_frm <- feols(
  rd_intensity ~ dcs + dcs:centrality_2022 + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
m_log_2022_frm <- feols(
  log_rd_intensity ~ dcs + dcs:centrality_2022 + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
cat("\n=== 2022 centrality, firm-clustered SE ===\n");      print(summary(m_main_2022_frm))
cat("\n=== 2022 centrality, log, firm-clustered SE ===\n"); print(summary(m_log_2022_frm))

# ------------------------------------------------------------
# 9. GROUPED CENTRALITY (firm-clustered SE)
# ------------------------------------------------------------
m_grouped_frm <- feols(
  rd_intensity ~ dcs * centrality_group + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
m_grouped_log_frm <- feols(
  log_rd_intensity ~ dcs * centrality_group + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
m_grouped_2022_frm <- feols(
  rd_intensity ~ dcs * centrality_group_2022 + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
m_grouped_log_2022_frm <- feols(
  log_rd_intensity ~ dcs * centrality_group_2022 + size + leverage + profitability |
    industry_code + fyear,
  data = df, vcov = ~ gvkey
)
cat("\n=== Grouped centrality, firm-clustered SE ===\n");       print(summary(m_grouped_frm))
cat("\n=== Grouped centrality (log), firm-clustered SE ===\n"); print(summary(m_grouped_log_frm))
cat("\n=== 2022 grouped centrality, firm-clustered SE ===\n");  print(summary(m_grouped_2022_frm))
cat("\n=== 2022 grouped centrality (log), firm-clustered SE ===\n");
print(summary(m_grouped_log_2022_frm))

# ------------------------------------------------------------
# 10. SAVE MODELS
# ------------------------------------------------------------
saveRDS(
  list(
    # Main spec with three SE flavors
    main_het      = m_main_het,
    main_frm      = m_main_frm,
    main_2way     = m_main_2way,
    # Log default
    log_frm       = m_log_frm,
    # Interaction interpretation
    centered_frm  = m_centered_frm,
    # Industry x year FE
    indyr_frm     = m_indyr_frm,
    # Post-IPO subsample
    post_frm      = m_post_frm,
    # Directed centrality
    down_frm      = m_down_frm,
    up_frm        = m_up_frm,
    both_frm      = m_both_frm,
    # 2022 centrality
    main_2022_frm = m_main_2022_frm,
    log_2022_frm  = m_log_2022_frm,
    # Grouped centrality
    grouped_frm           = m_grouped_frm,
    grouped_log_frm       = m_grouped_log_frm,
    grouped_2022_frm      = m_grouped_2022_frm,
    grouped_log_2022_frm  = m_grouped_log_2022_frm
  ),
  "clean_data/models/all_models.rds"
)

saveRDS(df, "clean_data/models/regression_df.rds")

cat("\nSaved: clean_data/models/all_models.rds\n")
cat("Saved: clean_data/models/regression_df.rds\n")
