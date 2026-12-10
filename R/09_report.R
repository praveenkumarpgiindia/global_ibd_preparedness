# Self-contained R Markdown report and searchable local review index.

html_escape_report <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

write_display_crosswalk <- function(paths) {
  x <- data.frame(old_display = c("Main Table 1", "Main Figure 1", "Main Figures 3a and 3b", "Main Figures 4a and 4b",
    "Main Figure 5", "Main Figure 6", "Main Table 2", "Main Figure 2", "Appendix 5 Figure 1", "Appendix 5 Figure 2",
    "Appendix 5 Figure 3", "Appendix 5 Figure 4", "Additional score checks", "Restricted profession comparison",
    "Policy item distributions"), final_display = c("Table 1", "Figure 1", "Figure 2A–B", "Figure 3A–B",
    "Figure 4", "Figure 5", "Supplementary median-split table", "Supplementary Figure 1", "Supplementary Figure 2",
    "Supplementary Figure 3", "Supplementary Figure 4", "Supplementary Figure 5A–B", "Supplementary Figure 6",
    "Supplementary Figure 7", "Supplementary Figure 8"), title = c("Respondent characteristics",
    "Geographic representation", "Multidisciplinary support and diagnostic access", "Care delays and diagnostic confusion",
    "Therapeutic access", "Surgical capacity", "Median-split respondent characteristics", "Clinical comfort",
    "Education and training", "Research participation and priorities", "Sociocultural barriers and perceived contributors to inequity",
    "Continuous preparedness-score distribution", "Preparedness-score sensitivity analyses", "Clinical comfort among GI/IBD physicians",
    "Policy and programme availability"), location = c(rep("Main manuscript", 6), rep("Supplement",
    9)), file = c("Table1_demographics_wide.csv", "Figure_1_Geographic_Representation", "Figure_2_Multidisciplinary_and_Diagnostic_Access",
    "Figure_3_Delays_and_Diagnostic_Confusion", "Figure_4_Therapy_Access", "Figure_5_Surgical_Capacity",
    "TableS_median_split_wide.csv", "Supplementary_Figure_1_Comfort_Difficult_IBD", "Supplementary_Figure_2_Education_Training",
    "Supplementary_Figure_3_Research_Participation_and_Gaps", "Supplementary_Figure_4_Policy_Sociocultural",
    "Supplementary_Figure_5_Preparedness_Distribution", "Supplementary_Figure_6_Score_Sensitivity",
    "Supplementary_Figure_7_GI_IBD_Clinical_Comfort", "Supplementary_Figure_8_Policy_Availability"),
    stringsAsFactors = FALSE)
  stopifnot(sum(x$location == "Main manuscript") == 6)
  readr::write_csv(x, file.path(paths$tables, "figure_table_crosswalk.csv"))
  x
}

write_document_manifests <- function(root = getwd()) {
  paths <- report_paths(root)
  x <- write_display_crosswalk(paths)
  denom_file <- file.path(paths$tables, "figure_item_denominators.csv")
  den <- if (file.exists(denom_file))
    read_report_csv(denom_file) else data.frame()
  income_abbrev <- c(`Low income` = "LIC", `Lower middle income` = "LMIC", `Upper middle income` = "UMIC",
    `High income` = "HIC")
  denom_note <- function(stems) {
    z <- den[den$figure %in% stems, , drop = FALSE]
    if (!nrow(z))
      return("")
    details <- vapply(names(income_abbrev), function(g) {
      n <- z$denominator[z$group == g]
      if (!length(n))
        return("")
      rng <- range(n)
      paste0(income_abbrev[g], " ", if (rng[1] == rng[2])
        rng[1] else paste(rng, collapse = "–"))
    }, character(1))
    paste0("Valid respondent denominators (range across items): ", paste(details, collapse = "; "),
      ".")
  }
  captions <- c(Figure_1_Geographic_Representation = "Countries/economies represented by the 2,663 included respondents, shaded by World Bank FY2025 income classification. The analytic cohort comprises 101 countries/economies; approximate location markers include small economies absent from the polygon layer. Marker size increases with respondent count. Grey polygons indicate no included respondents. Country-level counts are reported in the supplementary country table.",
    Figure_2_Multidisciplinary_and_Diagnostic_Access = paste("A, reported multidisciplinary services. B, access to diagnostic investigations. Bars show the proportion of valid responses for each item; the N in each column header is the full income-group cohort count. Multiple-response service categories need not sum to 100%.",
      denom_note(c("Figure_2a_Multidisciplinary_Access", "Figure_2b_Diagnostic_Access"))), Figure_3_Delays_and_Diagnostic_Confusion = paste("A, reported delays across four stages of IBD care, excluding Not sure and missing responses. B, conditions ranked first as diagnostic confusion preceding Crohn's disease or ulcerative colitis diagnosis; denominators are valid rankings for each item. Header N denotes the full income-group cohort count.",
      denom_note(c("Figure_3a_Diagnostic_Delays", "Figure_3b_Misdiagnosis"))), Figure_4_Therapy_Access = paste("Reported access to 20 specified therapies. The four access categories retain their questionnaire meanings. Bars use valid responses to each therapy item; the display comprises the 20 named therapy items.",
      denom_note("Figure_4_Therapy_Access")), Figure_5_Surgical_Capacity = paste("Reported available procedures and surgical approaches. Procedure availability permits multiple responses. Percentages use item-specific valid response denominators.",
      denom_note("Figure_5_Surgical_Capacity")), Supplementary_Figure_1_Comfort_Difficult_IBD = paste("Reported comfort in five challenging IBD care scenarios across the full cohort. Bars use valid responses for each scenario.",
      denom_note("Supplementary_Figure_1_Comfort_Difficult_IBD")), Supplementary_Figure_2_Education_Training = paste("Reported education/training opportunities and barriers to accessing educational resources. Multiple responses were permitted; percentages need not total 100%.",
      denom_note("Supplementary_Figure_2_Education_Training")), Supplementary_Figure_3_Research_Participation_and_Gaps = paste("Reported research participation and research gaps ranked first. Participation permits multiple responses. Ranked gaps use valid rankings for each item.",
      denom_note("Supplementary_Figure_3_Research_Participation_and_Gaps")), Supplementary_Figure_4_Policy_Sociocultural = paste("Reported impact of sociocultural barriers and perceived contributors to inequitable IBD care ranked first. These are respondent perceptions; they do not establish causal effects.",
      denom_note("Supplementary_Figure_4_Policy_Sociocultural")), Supplementary_Figure_5_Preparedness_Distribution = "A, distributions of the primary item-weighted preparedness score. Boxes indicate the median and interquartile range and whiskers extend to 1.5 times the interquartile range. B, empirical cumulative distributions of the same score. Scores are means of available values from 81 specified items on a 0–2 range; larger values indicate greater reported preparedness. The number with a valid score is shown by income group.",
    Supplementary_Figure_6_Score_Sensitivity = "Distributions under the main and three supplementary score specifications using identical response coding. Supplement A gives equal weight to available domain means. Supplement B additionally requires at least seven computable domains. Supplement C averages items among respondents with at least 41 of 81 items scored. A domain is computable from at least one valid item. Boxes show medians and interquartile ranges; contributing respondent counts are displayed.",
    Supplementary_Figure_7_GI_IBD_Clinical_Comfort = "Reported comfort restricted to general gastroenterologists and physicians with IBD-specific training. Header N is the restricted subgroup count; each bar uses valid responses for that scenario. Country support and country-clustered CR2 comparisons for the restricted analysis are provided in the supplementary inference tables.",
    Supplementary_Figure_8_Policy_Availability = "Reported availability of 12 policies and programmes. Yes, No and Not sure percentages use all respondents who answered each item (Yes + No + Not sure); only blank responses are excluded from these bars. The preparedness score assigns Yes 2 and No 0, with Not sure unscored. Supplementary Table S12 reports all three response counts, answered and known-response denominators, separate blank counts, and conditional Yes/No percentages among known responses.")
  figures <- x[!grepl("\\.csv$", x$file), ]
  figures <- figures[figures$file != "Figure_1_Geographic_Representation" |
    file.exists(file.path(paths$figures, paste0(figures$file, ".png"))), , drop = FALSE]
  figures$caption <- unname(captions[figures$file])
  figures$png_path <- file.path(paths$figures, paste0(figures$file, ".png"))
  figures$pdf_path <- file.path(paths$figures, paste0(figures$file, ".pdf"))
  readr::write_csv(figures, file.path(paths$tables, "figure_document_manifest.csv"))
  table_files <- list.files(paths$tables, pattern = "\\.csv$", full.names = TRUE)
  table_files <- table_files[!grepl("(_long|all_response_distributions|_manifest|crosswalk|report_table_index)\\.csv$",
    table_files)]
  tables <- data.frame(file = basename(table_files), csv_path = table_files, stringsAsFactors = FALSE)
  stems <- tools::file_path_sans_ext(tables$file)
  tables$title <- unname(table_display_titles[stems])
  tables$title[is.na(tables$title)] <- gsub("_", " ", stems[is.na(tables$title)])
  tables$location <- ifelse(stems == "Table1_demographics_wide", "Main manuscript", "Supplement")
  tables$footnote <- vapply(stems, table_note, character(1))
  readr::write_csv(tables, file.path(paths$tables, "table_document_manifest.csv"))
  invisible(list(figures = figures, tables = tables))
}

write_review_index <- function(root = getwd()) {
  paths <- report_paths(root)
  crosswalk <- write_display_crosswalk(paths)
  index_file <- file.path(paths$tables, "report_table_index.csv")
  index <- if (file.exists(index_file))
    read_report_csv(index_file) else data.frame()
  figures <- crosswalk[!grepl("\\.csv$", crosswalk$file), ]
  figures <- figures[figures$file != "Figure_1_Geographic_Representation" |
    file.exists(file.path(paths$figures, paste0(figures$file, ".png"))), , drop = FALSE]
  cards <- vapply(seq_len(nrow(figures)), function(i) {
    z <- figures[i, ]
    paste0("<article class=\"figure-card searchable\"><h3>", html_escape_report(z$final_display),
      "</h3><p>", html_escape_report(z$title), "</p><a href=\"../figures/", z$file, ".png\">",
      "<img loading=\"lazy\" src=\"../figures/", z$file, ".png\" alt=\"", html_escape_report(z$title),
      "\" /></a>", "<p><a href=\"../figures/", z$file, ".pdf\">PDF</a> · <a href=\"../figures/",
      z$file, ".svg\">SVG</a> · ", "<a href=\"../figures/", z$file, ".png\">PNG</a></p></article>")
  }, character(1))
  rows <- if (nrow(index))
    vapply(seq_len(nrow(index)), function(i) {
      z <- index[i, ]
      paste0("<tr class=\"searchable\"><td>", html_escape_report(z$kind), "</td><td><a href=\"",
        z$path, "\">", html_escape_report(z$title), "</a></td><td><a href=\"", z$source, "\">CSV</a></td></tr>")
    }, character(1)) else ""
  css <- paste0("body{font:16px/1.55 system-ui,-apple-system,Arial,sans-serif;margin:0;color:#263746;background:#f5f7f9}",
    "header{background:#154f73;color:white;padding:40px max(5vw,24px)}h1{margin:0;font-size:32px}header p{max-width:900px}",
    "main{max-width:1250px;margin:auto;padding:28px}h2{font-size:25px;color:#154f73;margin-top:36px}",
    "a{color:#125a88}header a{color:white}.lead{background:white;border-left:4px solid #438aaf;padding:20px;margin-bottom:24px}",
    "input{font:inherit;box-sizing:border-box;width:100%;padding:12px;border:1px solid #c5d1d9;border-radius:5px}",
    "table{border-collapse:collapse;width:100%;background:white}th,td{text-align:left;padding:10px 14px;border-bottom:1px solid #e1e7eb}",
    "th{background:#e5edf3}.figures{display:grid;grid-template-columns:repeat(auto-fit,minmax(350px,1fr));gap:20px}",
    ".figure-card{background:white;padding:18px;border:1px solid #dce5eb;border-radius:5px}.figure-card img{width:100%;height:auto}",
    ".figure-card h3{margin:0;color:#154f73}footer{margin-top:36px;font-size:14px;color:#586a78}.hidden{display:none!important}")
  html <- paste0("<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">",
    "<title>Global IBD preparedness — final analysis review</title><style>", css, "</style></head><body>",
    "<header><h1>Global IBD preparedness</h1><p>Final analysis review · World Bank FY2025 · R tables, figures and reproducible report</p>",
    "<p><a href=\"IBD_Analysis_Report.html\">Open the complete analysis report</a></p></header><main>",
    "<div class=\"lead\"><strong>Primary analysis:</strong> item-weighted continuous score from 81 specified items. ",
    "Supplementary analyses examine equal-domain weighting, coverage of at least seven domains, and at least 41 completed items. ",
    "The median split is supplementary. Main display set: Table 1 and Figures 1–5; Figure 1 is omitted when optional map geometry is unavailable.</div>", "<label for=\"filter\"><strong>Find a table or figure</strong></label><input id=\"filter\" type=\"search\" placeholder=\"Search by question, topic or analysis\">",
    "<h2>Tables and numerical results</h2><table><thead><tr><th>Type</th><th>Result</th><th>Download</th></tr></thead><tbody>",
    paste(rows, collapse = "\n"), "</tbody></table><h2>Figures</h2><div class=\"figures\">", paste(cards,
      collapse = "\n"), "</div>", "<footer>Tables and graphics are generated from the final R analysis. CSV files provide numerical values; PNG, PDF and SVG figures are available for review and publication. ",
    "See the report for denominators, uncertainty and score specifications.</footer></main>", "<script>document.getElementById(\"filter\").addEventListener(\"input\",function(){const q=this.value.toLowerCase();document.querySelectorAll(\".searchable\").forEach(el=>el.classList.toggle(\"hidden\",!el.textContent.toLowerCase().includes(q)));});</script>",
    "</body></html>")
  writeLines(html, file.path(paths$html, "index.html"), useBytes = TRUE)
  invisible(file.path(paths$html, "index.html"))
}

render_final_report <- function(root = getwd()) {
  paths <- report_paths(root)
  if (!rmarkdown::pandoc_available()) {
    candidates <- c("/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64",
      "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/x86_64")
    available <- candidates[file.exists(file.path(candidates, "pandoc"))]
    if (length(available))
      Sys.setenv(RSTUDIO_PANDOC = available[1])
  }
  if (!rmarkdown::pandoc_available())
    stop("Pandoc is required; open this R project in RStudio and knit report.Rmd.")
  rmarkdown::render(file.path(paths$root, "report.Rmd"), output_file = "IBD_Analysis_Report.html",
    output_dir = paths$html, knit_root_dir = paths$root, envir = new.env(parent = globalenv()), quiet = TRUE)
  write_review_index(root)
  write_document_manifests(root)
  invisible(file.path(paths$html, "IBD_Analysis_Report.html"))
}
