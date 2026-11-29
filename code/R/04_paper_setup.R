# Step 4. Setup shared by the whole paper: packages, folders, options and the ARC chart and table style.
# Sourced first by tb_jkn_report_EN.qmd. All paths are relative to the analysis folder (Quarto runs the chunks of a document in
# the folder of the document). Reads R/arc_style.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ---------------------------------------------------------
.pkgs <- c("data.table", "bit64", "svglite", "dplyr", "tidyr", "tibble", "stringr", "forcats", "ggplot2", "scales", "patchwork",
           "ggrepel", "knitr", "writexl", "sf", "rmapshaper", "jsonlite")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
# data.table is attached first, so that the functions of dplyr keep their names in the exhibits
suppressPackageStartupMessages(library(data.table))
invisible(lapply(c("bit64", "svglite", "dplyr", "tidyr", "tibble", "stringr", "forcats", "ggplot2", "scales", "patchwork", "ggrepel"),
                 function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))

# ---- options and folders ------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
OUT_DIR <- "outputs"                              # tables (csv), the workbook and the register of numbers
dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)

# ---- ARC house style: theme_arc() for charts, centre palette by name, figures drawn at the width they are shown ---------
source("R/arc_style.R")
arc_fig_width(8)
