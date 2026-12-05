#!/usr/bin/env Rscript
# Fresh-session entry point. R is the authoritative analysis; Python is a separate audit.
source_files <- Filter(Negate(is.null), lapply(sys.frames(), function(frame) frame$ofile))
entry <- if (length(source_files)) tail(source_files, 1)[[1]] else NULL
if (is.null(entry)) {
  args <- commandArgs(trailingOnly = FALSE)
  entry <- sub("^--file=", "", args[grepl("^--file=", args)])
}
PROJECT <- if (length(entry)) normalizePath(dirname(entry)) else normalizePath(getwd())
source(file.path(PROJECT, "run_analysis.R"))
for (f in c("07_tables.R", "08_figures.R", "09_report.R")) source(file.path(PROJECT, "R", f))
render_final_figures(PROJECT)
render_final_tables(PROJECT)
render_final_report(PROJECT)
cat("Analysis, tables, figures and HTML report generated. Run python/verify_independent.py separately.\n")
