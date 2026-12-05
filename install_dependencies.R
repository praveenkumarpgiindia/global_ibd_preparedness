#!/usr/bin/env Rscript
# Run once in RStudio or with Rscript. No package installation occurs in analysis scripts.
pkgs <- c("readr", "dplyr", "tidyr", "stringr", "stringi", "tibble", "digest", "jsonlite", "clubSandwich",
  "ggplot2", "sf", "patchwork", "gt", "rmarkdown", "knitr", "scales", "svglite")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
cat("Required R packages are available.\n")
