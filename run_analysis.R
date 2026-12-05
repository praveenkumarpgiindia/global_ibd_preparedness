#!/usr/bin/env Rscript
source_files <- Filter(Negate(is.null), lapply(sys.frames(), function(frame) frame$ofile))
entry <- if (length(source_files)) tail(source_files, 1)[[1]] else NULL
if (is.null(entry)) {
  args <- commandArgs(trailingOnly = FALSE)
  entry <- sub("^--file=", "", args[grepl("^--file=", args)])
}
PROJECT <- if (length(entry)) normalizePath(dirname(entry)) else normalizePath(getwd())
options(stringsAsFactors = FALSE)
if (dir.exists(file.path(PROJECT, ".Rlibrary"))) .libPaths(c(file.path(PROJECT, ".Rlibrary"), .libPaths()))
for (d in c("data", "tables", "figures", "html", "validation")) dir.create(file.path(PROJECT, "outputs",
  d), recursive = TRUE, showWarnings = FALSE)
for (f in c("00_utils.R", "01_data.R", "02_scoring.R", "03_descriptive_helpers.R", "04_summaries.R",
  "05_inference.R")) source(file.path(PROJECT, "R", f))
cat("Preparing the original cohort from the source export\n")
a <- prepare_data()
cat("Computing the final score and agreed sensitivity analyses\n")
z <- build_scores(a$cohort, a$metadata)
cat("Generating descriptive tables, coverage and internal consistency\n")
b <- summarise_final(a$cohort, z, a$metadata)
demographic_tests(b$descriptive_cohort, z$scores)
cat("Estimating CR2 contrasts and small-sample omnibus checks\n")
inf <- run_inference(a$cohort, z, b$endpoints)
capture.output(sessionInfo(), file = file.path(PROJECT, "outputs", "validation", "R_sessionInfo.txt"))
writeLines(format(Sys.time(), tz = "UTC", usetz = TRUE), file.path(PROJECT, "outputs", "validation",
  "analysis_completed_UTC.txt"))
cat("Final analysis complete.\n")
