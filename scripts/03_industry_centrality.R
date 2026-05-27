# ============================================================
# 03 - INDUSTRY CENTRALITY
# ============================================================
# Computes undirected, downstream (customer-hub), and upstream
# (supplier-hub) eigenvector centrality from BEA Use matrices.
# For matrix A where A[i,j] = input from i used to produce j:
#   downstream = in-eigenvector centrality on A (buys from central industries)
#   upstream   = in-eigenvector centrality on t(A) (supplies to central industries)
# ============================================================

source("scripts/00_setup.R")

raw_path   <- "raw_data"
clean_path <- "clean_data"

# ------------------------------------------------------------
# Helper: read a BEA Use matrix from the standard layout
# ------------------------------------------------------------
read_bea_matrix <- function(path) {
  io_raw <- read_excel(path, col_names = FALSE)

  # Column codes are in row 6, starting in column 3
  col_codes <- as.character(unlist(io_raw[6, 3:ncol(io_raw)]))

  # Strip the 7 header rows
  io_data <- io_raw[-(1:7), ]

  # Drop legend / note rows
  io_data <- io_data %>%
    filter(
      !is.na(io_data[[1]]),
      !grepl("Legend", io_data[[1]], ignore.case = TRUE),
      !grepl("Note",   io_data[[1]], ignore.case = TRUE)
    )

  row_codes <- as.character(io_data[[1]])
  row_desc  <- as.character(io_data[[2]])

  io_matrix <- io_data[, 3:ncol(io_data)] %>%
    mutate(across(everything(), as.character)) %>%
    mutate(across(everything(),
                  ~ ifelse(.x %in% c("---", "----", "", "NA", "NaN"), "0", .x))) %>%
    mutate(across(everything(), ~ gsub(",", "", .x))) %>%
    mutate(across(everything(), as.numeric)) %>%
    as.matrix()

  colnames(io_matrix) <- col_codes
  rownames(io_matrix) <- row_codes

  list(matrix = io_matrix, row_desc = row_desc, row_codes = row_codes)
}

# ------------------------------------------------------------
# Helper: drop government sectors, return square industry matrix
# ------------------------------------------------------------
clean_matrix <- function(io_matrix, drop_codes) {
  keep_codes <- setdiff(
    intersect(rownames(io_matrix), colnames(io_matrix)),
    drop_codes
  )
  out <- io_matrix[keep_codes, keep_codes, drop = FALSE]

  stopifnot(nrow(out) == ncol(out))
  stopifnot(identical(rownames(out), colnames(out)))
  if (any(is.na(out)))   stop("I-O matrix contains NA values.")

  # Floor negative entries at zero. BEA tables occasionally contain
  # small negative cells from accounting adjustments (e.g. scrap,
  # inventory revisions). Negative weights make eigenvector centrality
  # numerically unstable (complex eigenpairs), so we set them to zero.
  if (any(out < 0)) {
    n_neg <- sum(out < 0)
    max_neg <- min(out)
    warning(sprintf(
      "I-O matrix contains %d negative cells (min = %.4f). Setting to zero.",
      n_neg, max_neg))
    out[out < 0] <- 0
  }

  out
}

# ------------------------------------------------------------
# Helper: three centrality variants from one matrix
# ------------------------------------------------------------
compute_centrality_variants <- function(io_matrix) {

  # mode = "max": take the larger of A[i,j] and A[j,i] for the undirected graph
  g_und <- graph_from_adjacency_matrix(
    io_matrix, mode = "max", weighted = TRUE, diag = FALSE
  )
  ec_und <- eigen_centrality(
    g_und, directed = FALSE, weights = E(g_und)$weight
  )

  # Downstream / customer-hub: directed graph on A
  # incoming edge weight A[i, j] = i sells to j  =>  centrality of j
  g_down <- graph_from_adjacency_matrix(
    io_matrix, mode = "directed", weighted = TRUE, diag = FALSE
  )
  ec_down <- eigen_centrality(
    g_down, directed = TRUE, weights = E(g_down)$weight
  )

  # Upstream / supplier-hub: directed graph on t(A)
  g_up <- graph_from_adjacency_matrix(
    t(io_matrix), mode = "directed", weighted = TRUE, diag = FALSE
  )
  ec_up <- eigen_centrality(
    g_up, directed = TRUE, weights = E(g_up)$weight
  )

  data.frame(
    industry_code        = rownames(io_matrix),
    centrality_und       = as.numeric(ec_und$vector),
    centrality_down      = as.numeric(ec_down$vector),
    centrality_up        = as.numeric(ec_up$vector),
    stringsAsFactors     = FALSE
  )
}

# ============================================================
# RUN: 2017 BASELINE
# ============================================================

bea17       <- read_bea_matrix(file.path(raw_path, "Input.Output.xlsx"))
drop_codes  <- c("GFGN", "GFE", "GFGD", "GSLG", "GSLE")

mat17       <- clean_matrix(bea17$matrix, drop_codes)
cent17      <- compute_centrality_variants(mat17)

# Attach descriptions
lookup17 <- data.frame(
  industry_code = rownames(mat17),
  industry_desc = bea17$row_desc[match(rownames(mat17), bea17$row_codes)]
) %>% distinct()

centrality_2017 <- cent17 %>%
  left_join(lookup17, by = "industry_code") %>%
  rename(
    eigenvector_centrality      = centrality_und,   # keep old name for the baseline
    eigenvector_centrality_down = centrality_down,
    eigenvector_centrality_up   = centrality_up
  )

cat("\n2017 centrality summary (undirected):\n")
print(summary(centrality_2017$eigenvector_centrality))
cat("\n2017 centrality summary (downstream / customer):\n")
print(summary(centrality_2017$eigenvector_centrality_down))
cat("\n2017 centrality summary (upstream / supplier):\n")
print(summary(centrality_2017$eigenvector_centrality_up))

# Correlations among the three measures (sanity check)
cat("\nCorrelations among 2017 centrality measures:\n")
print(round(cor(centrality_2017[, c(
  "eigenvector_centrality",
  "eigenvector_centrality_down",
  "eigenvector_centrality_up"
)]), 3))

# Top-10 industries by each measure
cat("\nTop 10 by UNDIRECTED centrality (2017):\n")
print(centrality_2017 %>% arrange(desc(eigenvector_centrality)) %>%
        select(industry_code, industry_desc, eigenvector_centrality) %>% head(10))

cat("\nTop 10 by DOWNSTREAM centrality (2017):\n")
print(centrality_2017 %>% arrange(desc(eigenvector_centrality_down)) %>%
        select(industry_code, industry_desc, eigenvector_centrality_down) %>% head(10))

cat("\nTop 10 by UPSTREAM centrality (2017):\n")
print(centrality_2017 %>% arrange(desc(eigenvector_centrality_up)) %>%
        select(industry_code, industry_desc, eigenvector_centrality_up) %>% head(10))


# ============================================================
# RUN: 2022 SENSITIVITY
# ============================================================

bea22  <- read_bea_matrix(file.path(path.expand("~/Downloads"), "BEA22.xlsx"))
mat22  <- clean_matrix(bea22$matrix, drop_codes)
cent22 <- compute_centrality_variants(mat22)

lookup22 <- data.frame(
  industry_code = rownames(mat22),
  industry_desc = bea22$row_desc[match(rownames(mat22), bea22$row_codes)]
) %>% distinct()

centrality_2022 <- cent22 %>%
  left_join(lookup22, by = "industry_code") %>%
  rename(
    eigenvector_centrality_2022      = centrality_und,
    eigenvector_centrality_down_2022 = centrality_down,
    eigenvector_centrality_up_2022   = centrality_up
  )

cat("\n2022 centrality summary (undirected):\n")
print(summary(centrality_2022$eigenvector_centrality_2022))


# ============================================================
# COMBINE & SAVE
# ============================================================

centrality_df <- centrality_2017 %>%
  full_join(
    centrality_2022 %>% select(-industry_desc),
    by = "industry_code"
  )

write_csv(centrality_df, file.path(clean_path, "industry_centrality.csv"))

# ============================================================
# 2017 vs 2022 STABILITY CHECK
# ============================================================
centrality_compare <- centrality_df %>%
  filter(
    !is.na(eigenvector_centrality),
    !is.na(eigenvector_centrality_2022)
  ) %>%
  mutate(
    centrality_change = eigenvector_centrality_2022 - eigenvector_centrality,
    abs_change        = abs(centrality_change)
  )

pearson_cor  <- cor(centrality_compare$eigenvector_centrality,
                    centrality_compare$eigenvector_centrality_2022,
                    use = "complete.obs")
spearman_cor <- cor(centrality_compare$eigenvector_centrality,
                    centrality_compare$eigenvector_centrality_2022,
                    method = "spearman", use = "complete.obs")

cat("\nPearson  2017 vs 2022 (undirected):", round(pearson_cor, 3),  "\n")
cat("Spearman 2017 vs 2022 (undirected):",   round(spearman_cor, 3), "\n")

write_csv(centrality_compare,
          file.path(clean_path, "industry_centrality_2017_2022_comparison.csv"))

cat("\nSaved files:\n")
cat("- clean_data/industry_centrality.csv\n")
cat("- clean_data/industry_centrality_2017_2022_comparison.csv\n")
