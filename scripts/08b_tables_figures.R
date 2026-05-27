# ============================================================
# 08b - TABLES AND FIGURES
# ============================================================

source("scripts/00_setup.R")

models <- readRDS("clean_data/models/all_models.rds")
df     <- readRDS("clean_data/models/regression_df.rds")
panel  <- read_csv("clean_data/final_panel_with_centrality.csv",
                   show_col_types = FALSE)
psm_model <- readRDS("clean_data/psm_model.rds")

# ============================================================
# FIGURE 1 - LOVE PLOT
# ============================================================
bal <- bal.tab(psm_model)

balance_df <- as.data.frame(bal$Balance) %>%
  rownames_to_column("variable") %>%
  filter(variable %in% c("size", "leverage", "profitability")) %>%
  select(variable, Diff.Un, Diff.Adj) %>%
  rename(before = Diff.Un, after = Diff.Adj) %>%
  pivot_longer(c(before, after), names_to = "sample", values_to = "smd") %>%
  mutate(
    sample   = factor(sample,
                      levels = c("before", "after"),
                      labels = c("Before matching", "After matching")),
    variable = factor(variable,
                      levels = c("size", "leverage", "profitability"),
                      labels = c("Log(assets)", "Leverage", "Profitability"))
  )

love_plot <- ggplot(balance_df, aes(x = smd, y = variable, shape = sample, fill = sample)) +
  geom_vline(xintercept = 0, linewidth = 0.6) +
  geom_vline(xintercept = c(-0.1, 0.1), linetype = "dashed", colour = "grey40") +
  geom_point(size = 3.5, colour = "black", stroke = 0.9) +
  scale_shape_manual(values = c("Before matching" = 21, "After matching" = 16)) +
  scale_fill_manual(values  = c("Before matching" = "white", "After matching" = "black")) +
  scale_x_continuous(limits = c(-1, 1), breaks = seq(-1, 1, 0.5)) +
  labs(title = "Covariate balance before and after propensity score matching",
       x = "Standardized mean difference", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5, face = "plain"),
        legend.position = "bottom", legend.title = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())

ggsave("figures/figure1_love_plot.png", love_plot, width = 7, height = 4, dpi = 300)

# ============================================================
# FIGURE 2 - CENTRALITY DISTRIBUTION
# ============================================================
centrality_dist <- df %>% distinct(industry_code, centrality)

fig_centrality <- ggplot(centrality_dist, aes(x = centrality)) +
  geom_histogram(bins = 20, fill = "grey75", colour = "black", linewidth = 0.3) +
  labs(x = "Industry Centrality", y = "Frequency") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

ggsave("figures/figure2_centrality_distribution.png",
       fig_centrality, width = 7, height = 4, dpi = 300)

# ============================================================
# FIGURE 3 - MARGINAL EFFECT (firm-clustered SE)
# ============================================================
m_main <- models$main_frm

centrality_seq <- seq(
  min(df$centrality, na.rm = TRUE),
  max(df$centrality, na.rm = TRUE),
  length.out = 200
)

b_dcs   <- coef(m_main)["dcs"]
b_int   <- coef(m_main)["dcs:centrality"]
V       <- vcov(m_main)
var_dcs <- V["dcs", "dcs"]
var_int <- V["dcs:centrality", "dcs:centrality"]
cov_di  <- V["dcs", "dcs:centrality"]

marginal_df <- data.frame(centrality = centrality_seq) %>%
  mutate(
    effect = b_dcs + b_int * centrality,
    se     = sqrt(var_dcs + (centrality^2) * var_int + 2 * centrality * cov_di),
    lower  = effect - 1.96 * se,
    upper  = effect + 1.96 * se
  )

observed_centrality <- df %>% distinct(industry_code, centrality)

fig_marginal <- ggplot(marginal_df, aes(x = centrality, y = effect)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey85", alpha = 0.6) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.6) +
  geom_rug(data = observed_centrality,
           aes(x = centrality), inherit.aes = FALSE,
           sides = "b", alpha = 0.5) +
  labs(x = "Industry centrality",
       y = "Estimated dual-class difference in R&D intensity") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5),
        panel.grid.minor = element_blank())

ggsave("figures/figure3_marginal_effect_firm_clustered.png",
       fig_marginal, width = 7, height = 4.5, dpi = 300)

# ============================================================
# FIGURE 4 (NEW) - DIRECTED CENTRALITY MARGINAL EFFECTS
# ============================================================
build_marginal <- function(model, var_name, df_in) {
  cent_seq <- seq(min(df_in[[var_name]], na.rm = TRUE),
                  max(df_in[[var_name]], na.rm = TRUE), length.out = 200)
  int_name <- paste0("dcs:", var_name)
  b_d  <- coef(model)["dcs"]
  b_i  <- coef(model)[int_name]
  Vm   <- vcov(model)
  v_d  <- Vm["dcs", "dcs"]
  v_i  <- Vm[int_name, int_name]
  c_di <- Vm["dcs", int_name]
  data.frame(
    centrality = cent_seq,
    effect     = b_d + b_i * cent_seq,
    se         = sqrt(v_d + (cent_seq^2) * v_i + 2 * cent_seq * c_di)
  ) %>% mutate(lower = effect - 1.96 * se, upper = effect + 1.96 * se)
}

marg_down <- build_marginal(models$down_frm, "centrality_down", df) %>%
  mutate(direction = "Downstream (customer hub)")
marg_up   <- build_marginal(models$up_frm,   "centrality_up",   df) %>%
  mutate(direction = "Upstream (supplier hub)")
marg_both <- bind_rows(marg_down, marg_up)

fig_directed <- ggplot(marg_both, aes(x = centrality, y = effect)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey85", alpha = 0.6) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.6) +
  facet_wrap(~ direction, scales = "free_x") +
  labs(x = "Industry centrality (direction-specific)",
       y = "Estimated dual-class difference in R&D intensity") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "plain"))

ggsave("figures/figure4_directed_marginal_effects.png",
       fig_directed, width = 9, height = 4.5, dpi = 300)

# ============================================================
# TABLE 2 - MAIN RESULTS WITH THREE SE FLAVORS
# ============================================================
table2 <- modelsummary(
  list(
    "Main, hetero SE"          = models$main_het,
    "Main, firm-clustered SE"  = models$main_frm,
    "Main, two-way clustered"  = models$main_2way,
    "Log, firm-clustered SE"   = models$log_frm
  ),
  coef_omit  = "Intercept",
  coef_map   = c(
    "dcs"               = "Dual-class",
    "dcs:centrality"    = "Dual-class x Centrality",
    "size"              = "Size",
    "leverage"          = "Leverage",
    "profitability"     = "Profitability"
  ),
  stars      = c("*" = .05, "**" = .01, "***" = .001),
  gof_omit   = "AIC|BIC|RMSE|Std.Errors|Within|Pseudo",
  notes      = c(
    "Cols 1-3: same point estimates and FE structure; only the variance estimator changes.",
    "Col 4: dependent variable is log(1 + R&D intensity).",
    "All models include industry and year fixed effects."
  ),
  output     = "tables/table2_main_three_se_flavors.txt"
)
cat("\nSaved: tables/table2_main_three_se_flavors.txt\n")

# ============================================================
# TABLE 3 - ROBUSTNESS
# ============================================================
table3 <- modelsummary(
  list(
    "Baseline (firm-clustered)"      = models$main_frm,
    "Mean-centered centrality"       = models$centered_frm,
    "Industry x year FE"             = models$indyr_frm,
    "Post-IPO subsample"             = models$post_frm
  ),
  coef_omit = "Intercept",
  coef_map  = c(
    "dcs"                 = "Dual-class",
    "dcs:centrality"      = "Dual-class x Centrality",
    "dcs:centrality_c"    = "Dual-class x Centrality (centered)",
    "size"                = "Size",
    "leverage"            = "Leverage",
    "profitability"       = "Profitability"
  ),
  stars     = c("*" = .05, "**" = .01, "***" = .001),
  gof_omit  = "AIC|BIC|RMSE|Std.Errors|Within|Pseudo",
  notes     = c(
    "All models use firm-clustered standard errors.",
    "Col 2 reports `dcs` evaluated at the sample mean of centrality.",
    "Col 3 uses industry-by-year fixed effects (industry^year).",
    "Col 4 restricts the sample to firm-years after the firm's reported IPO year."
  ),
  output    = "tables/table3_robustness.txt"
)
cat("Saved: tables/table3_robustness.txt\n")

# ============================================================
# TABLE 4 - DIRECTED CENTRALITY ROBUSTNESS
# ============================================================
table4 <- modelsummary(
  list(
    "Undirected (baseline)" = models$main_frm,
    "Downstream only"       = models$down_frm,
    "Upstream only"         = models$up_frm,
    "Both directions"       = models$both_frm
  ),
  coef_omit = "Intercept",
  coef_map  = c(
    "dcs"                       = "Dual-class",
    "dcs:centrality"            = "Dual-class x Centrality (undirected)",
    "dcs:centrality_down"       = "Dual-class x Centrality (downstream)",
    "dcs:centrality_up"         = "Dual-class x Centrality (upstream)",
    "size"                      = "Size",
    "leverage"                  = "Leverage",
    "profitability"             = "Profitability"
  ),
  stars     = c("*" = .05, "**" = .01, "***" = .001),
  gof_omit  = "AIC|BIC|RMSE|Std.Errors|Within|Pseudo",
  notes     = c(
    "Firm-clustered standard errors.",
    "Downstream = customer-hub eigenvector centrality (industries buying from central suppliers).",
    "Upstream = supplier-hub eigenvector centrality (industries supplying central buyers)."
  ),
  output    = "tables/table4_directed_centrality.txt"
)
cat("Saved: tables/table4_directed_centrality.txt\n")

# ============================================================
# TABLE 5 - 2022 CENTRALITY SENSITIVITY (firm-clustered SE)
# ============================================================
table5 <- modelsummary(
  list(
    "2017 centrality (baseline)"      = models$main_frm,
    "2022 centrality"                 = models$main_2022_frm,
    "2017 centrality, log"            = models$log_frm,
    "2022 centrality, log"            = models$log_2022_frm
  ),
  coef_omit = "Intercept",
  coef_map  = c(
    "dcs"                  = "Dual-class",
    "dcs:centrality"       = "Dual-class x Centrality (2017)",
    "dcs:centrality_2022"  = "Dual-class x Centrality (2022)",
    "size"                 = "Size",
    "leverage"             = "Leverage",
    "profitability"        = "Profitability"
  ),
  stars     = c("*" = .05, "**" = .01, "***" = .001),
  gof_omit  = "AIC|BIC|RMSE|Std.Errors|Within|Pseudo",
  notes     = "Firm-clustered standard errors. All models include industry and year fixed effects.",
  output    = "tables/table5_2022_sensitivity.txt"
)
cat("Saved: tables/table5_2022_sensitivity.txt\n")

# ============================================================
# TABLE 6 - GROUPED CENTRALITY (firm-clustered SE)
# ============================================================
table6 <- modelsummary(
  list(
    "2017 grouped"        = models$grouped_frm,
    "2017 grouped (log)"  = models$grouped_log_frm,
    "2022 grouped"        = models$grouped_2022_frm,
    "2022 grouped (log)"  = models$grouped_log_2022_frm
  ),
  coef_omit = "Intercept",
  stars     = c("*" = .05, "**" = .01, "***" = .001),
  gof_omit  = "AIC|BIC|RMSE|Std.Errors|Within|Pseudo",
  notes     = "Firm-clustered standard errors. Low centrality is the omitted category.",
  output    = "tables/table6_grouped_centrality.txt"
)
cat("Saved: tables/table6_grouped_centrality.txt\n")

cat("\nAll tables and figures written.\n")
