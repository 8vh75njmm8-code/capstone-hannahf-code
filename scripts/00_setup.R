# ============================================================
# SETUP
# ============================================================

# Core packages
library(tidyverse)
library(haven)
library(readxl)
library(janitor)

# Modelling & estimation
library(fixest)        # main regression engine, handles clustering natively
library(MatchIt)
library(cobalt)
library(lmtest)
library(sandwich)
library(broom)


# Reporting
library(modelsummary)
library(stargazer)
library(ggplot2)
library(scales)

# Network
library(igraph)

# Options
options(scipen = 999)

# Paths
raw_path     <- "raw_data"
clean_path   <- "clean_data"
output_path  <- "outputs"
table_path   <- "tables"
figure_path  <- "figures"

for (p in c(raw_path, clean_path, output_path, table_path, figure_path)) {
  dir.create(p, showWarnings = FALSE, recursive = TRUE)
}
