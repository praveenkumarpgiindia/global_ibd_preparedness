# Publication tables and complete HTML response tables, built from final R outputs.  No
# participant-level records are included in HTML table exports.

report_paths <- function(root = getwd()) {
  root <- normalizePath(root, mustWork = TRUE)
  list(root = root, data = file.path(root, "outputs", "data"), tables = file.path(root, "outputs",
    "tables"), figures = file.path(root, "outputs", "figures"), html = file.path(root, "outputs",
    "html"))
}

read_report_csv <- function(path) {
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE, name_repair = "minimal")
}

publication_gt <- function(data, title, note = NULL, group_col = NULL, row_col = NULL) {
  table <- gt::gt(data, groupname_col = group_col, rowname_col = row_col) |>
    gt::tab_header(title = title) |>
    gt::tab_options(table.font.names = c("Arial", "Helvetica", "sans-serif"), table.font.size = gt::px(12),
      heading.title.font.size = gt::px(20), heading.align = "left", column_labels.background.color = "#E9F0F5",
      column_labels.font.weight = "bold", row_group.background.color = "#F5F7F9", row_group.font.weight = "bold",
      table.border.top.color = "#154F73", table.border.top.width = gt::px(3), data_row.padding = gt::px(5),
      table.width = gt::pct(100), source_notes.font.size = gt::px(11)) |>
    gt::sub_missing(missing_text = "—")
  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  for (nm in numeric_cols) {
    x <- data[[nm]]
    decimals <- if (all(is.na(x) | abs(x - round(x)) < 1e-10))
      0 else 3
    if (grepl("(^p$|p_value|p_fdr|p_bh|p_adjust)", nm)) {
      table <- gt::fmt(table, columns = tidyselect::all_of(nm), fns = function(z) ifelse(is.na(z),
        "—", ifelse(z < 0.001, "<0.001", sprintf("%.3f", z))))
    } else {
      table <- gt::fmt_number(table, columns = tidyselect::all_of(nm), decimals = decimals, use_seps = TRUE)
    }
  }
  if (!is.null(note))
    table <- gt::tab_source_note(table, gt::md(note))
  table
}

save_publication_table <- function(table, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  gt::gtsave(table, filename = basename(file), path = dirname(file), inline_css = TRUE)
  stopifnot(file.exists(file), file.info(file)$size > 500)
}

table_display_titles <- c(Table1_demographics_wide = "Table 1. Respondent characteristics by income group",
  TableS_median_split_wide = "Supplementary table. Characteristics by median-split preparedness group",
  country_coverage = "Supplementary table. Country representation and score availability", score_summary_by_income = "Preparedness-score summaries by income group and analysis",
  score_CR2_contrasts = "Preparedness-score differences with country-clustered CR2 uncertainty", binary_CR2_contrasts = "Item-level income comparisons with country-clustered CR2 uncertainty",
  binary_country_support = "Respondents and countries contributing to item-level comparisons", contributing_item_domain_counts = "Numbers of contributing score items and domains",
  score_selection_by_profession_income_setting = "Score availability and coverage by respondent characteristics",
  internal_consistency = "Internal consistency of preparedness items and domains", scoring_dictionary = "Preparedness-score item coding dictionary",
  score_scenarios = "Primary and supplementary preparedness-score specifications", score_impact = "Audit of the original and final preparedness scores",
  policy_response_denominators = "Supplementary Table S12. Policy responses, including Not sure, with both denominators")

table_note <- function(stem) {
  if (stem == "policy_response_denominators")
    return(paste("Answered = Yes + No + Not sure; blank responses are excluded from this denominator and reported separately.",
      "Known = Yes + No. Known-response percentages are conditional on a Yes/No answer and are not percentages of all respondents who answered the item.",
      "Not sure remains missing in the preparedness composite. Policy items are descriptive; no additional hypothesis tests are performed."))
  if (stem == "Table1_demographics_wide")
    return(paste("Values are n (%) unless specified. Percentages use available responses for each characteristic.",
      "Missing rows use the full income-group denominator. Multiple-response categories may total more than 100%.",
      "Income classification: World Bank FY2025."))
  if (stem == "TableS_median_split_wide")
    return(paste("Secondary descriptive comparison using the median of the final item-weighted score.",
      "These are relative sample groups, not validated categories of preparedness.", "The continuous score is the principal analysis."))
  if (grepl("omnibus", stem))
    return(paste("Supplementary overall income-group tests use country-clustered CR2 covariance and the approximate Hotelling T-squared (HTZ) test.",
      "Numerator and denominator degrees of freedom are reported. Non-estimable tests are left missing.",
      "Where shown, Benjamini–Hochberg adjustments are within question/outcome-definition families and separate from pairwise comparisons."))
  if (grepl("CR2", stem))
    return(paste("Country-clustered CR2 standard errors with contrast-specific Satterthwaite degrees of freedom.",
      "Confidence intervals are pointwise. Very low degrees of freedom indicate fragile precision;",
      "intervals are not truncated to a plausible outcome range. Non-estimable comparisons are left missing.",
      "Benjamini–Hochberg adjustments follow the reported analysis families."))
  if (stem == "internal_consistency")
    return(paste("Internal consistency describes association among items; it does not establish construct validity.",
      "The contributing sample and number of items are reported for each estimate."))
  if (stem == "score_impact")
    return("This audit is provided for review of numerical changes; it is not a separate primary analysis.")
  if (stem == "scoring_dictionary")
    return(paste("The composite contains 81 specified items. Q37: Yes 2, No 0, Not sure missing.",
      "Q12/Q17 access: No 0, Limited 2/3, Moderate 4/3, Full 2.", "Q17 catch-all rows do not contribute. Q22 Not relevant and Q14 Not sure are unscored."))
  "World Bank FY2025 income classification. Source: the reproducible R analysis accompanying this report."
}

build_policy_response_summary <- function(paths) {
  responses <- read_report_csv(file.path(paths$tables, "all_response_distributions.csv"))
  responses <- responses[grepl("^q37_[0-9]+$", responses$variable), , drop = FALSE]
  known <- responses |>
    dplyr::group_by(variable, item, income = group) |>
    dplyr::summarise(yes_n = sum(n[tolower(category) == "yes"]),
      no_n = sum(n[tolower(category) == "no"]), .groups = "drop")
  denominators <- read_report_csv(file.path(paths$tables, "unknown_response_denominators.csv"))
  denominators <- denominators[grepl("^q37_[0-9]+$", denominators$variable), , drop = FALSE]
  result <- dplyr::left_join(known, denominators, by = c("variable", "income")) |>
    dplyr::transmute(variable, item, income, cohort_n = total, answered_n = raw_answered,
      blank_n = total - raw_answered, known_n = valid_answered, yes_n, no_n,
      not_sure_n = excluded_unknown_or_not_relevant)
  stopifnot(nrow(result) == 48L, !anyNA(result),
    all(result$yes_n + result$no_n == result$known_n),
    all(result$known_n + result$not_sure_n == result$answered_n),
    all(result$answered_n + result$blank_n == result$cohort_n))
  overall <- result |>
    dplyr::group_by(variable, item) |>
    dplyr::summarise(dplyr::across(dplyr::ends_with("_n"), sum), .groups = "drop") |>
    dplyr::mutate(income = "Overall")
  result <- dplyr::bind_rows(result, overall) |>
    dplyr::mutate(yes_pct_all_answered = 100 * yes_n / answered_n,
      no_pct_all_answered = 100 * no_n / answered_n,
      not_sure_pct_all_answered = 100 * not_sure_n / answered_n,
      yes_pct_known = 100 * yes_n / known_n,
      no_pct_known = 100 * no_n / known_n)
  result <- result[order(as.integer(sub("q37_", "", result$variable)),
    match(result$income, c("Overall", "Low income", "Lower middle income", "Upper middle income", "High income"))), ]
  readr::write_csv(result, file.path(paths$tables, "policy_response_denominators.csv"))
  result
}

policy_response_gt <- function(data, title = table_display_titles[["policy_response_denominators"]]) {
  display <- data |>
    dplyr::transmute(item, Income = income, `Cohort N` = cohort_n, `Answered n` = answered_n,
      `Blank n` = blank_n, `Yes n (%)` = sprintf("%s (%.1f%%)", yes_n, yes_pct_all_answered),
      `No n (%)` = sprintf("%s (%.1f%%)", no_n, no_pct_all_answered),
      `Not sure n (%)` = sprintf("%s (%.1f%%)", not_sure_n, not_sure_pct_all_answered),
      `Known n` = known_n, `Yes % known` = sprintf("%.1f%%", yes_pct_known),
      `No % known` = sprintf("%.1f%%", no_pct_known))
  publication_gt(display, title, table_note("policy_response_denominators"),
    group_col = "item", row_col = "Income") |>
    gt::tab_spanner("Among all answered responses", columns = c(`Yes n (%)`, `No n (%)`, `Not sure n (%)`)) |>
    gt::tab_spanner("Conditional on Yes/No", columns = c(`Known n`, `Yes % known`, `No % known`))
}

render_response_tables <- function(paths) {
  file <- file.path(paths$tables, "all_response_distributions.csv")
  if (!file.exists(file))
    return(data.frame())
  data <- read_report_csv(file)
  data$question <- sub("^(q[0-9]+).*$", "\\1", data$variable)
  questions <- unique(data$question)
  questions <- questions[order(as.integer(sub("q", "", questions)))]
  index <- list()
  for (q in questions) {
    z <- data[data$question == q, , drop = FALSE]
    if ("response_type" %in% names(z) && all(z$response_type == "Rank")) {
      z <- z[order(match(z$variable, unique(z$variable)), suppressWarnings(as.numeric(z$category)),
        match(z$group, c("Low income", "Lower middle income", "Upper middle income", "High income"))),
        , drop = FALSE]
    }
    z$value <- ifelse(z$denominator > 0, sprintf("%s / %s (%.1f%%)", z$n, z$denominator, 100 * z$pct),
      "—")
    value_table <- z |>
      dplyr::select(variable, item, category, group, value) |>
      dplyr::distinct() |>
      tidyr::pivot_wider(names_from = group, values_from = value)
    group_order <- intersect(c("Low income", "Lower middle income", "Upper middle income", "High income"),
      names(value_table))
    value_table <- value_table[c("variable", "item", "category", group_order)]
    title <- paste0("Question ", sub("q", "", q), ". Response distributions by income group")
    note <- paste("Each cell is n / valid denominator (%). Denominators are item-specific.", "Uncertain or non-applicable responses designated missing by the analysis specification are excluded from valid denominators.",
      "Counts of unavailable responses are in the separate denominator table.", "Multiple-response percentages need not sum to 100%.")
    if ("response_type" %in% names(z) && all(z$response_type == "Rank"))
      note <- paste(note, "For ranked questions, 1 denotes the highest rank; the full distribution of ranks is shown.")
    if (q == "q17")
      note <- paste(note, "The ALL are available, Other and Don’t know rows are retained descriptively but excluded from the preparedness score.")
    if (q == "q37") {
      title <- "Question 37. Yes/No percentages conditional on a known response"
      note <- paste("Each cell is n / (Yes + No) (%). These conditional percentages exclude Not sure and blank responses.",
        "They do not represent percentages of everyone who answered the item. See [Supplementary Table S12](../tables/policy_response_denominators.html)",
        "for Yes, No and Not sure among all answered responses, both denominators and separate blank counts.",
        "Not sure remains missing in the preparedness composite.")
    }
    out <- file.path(paths$html, "questions", paste0(toupper(q), ".html"))
    save_publication_table(publication_gt(value_table, title, note, group_col = "item", row_col = "category"),
      out)
    denom <- z |>
      dplyr::select(variable, item, group, denominator, group_n, missing_n, invalid_n) |>
      dplyr::distinct()
    denom$unavailable_n <- denom$group_n - denom$denominator
    denom_note <- "Unavailable responses are the difference between the full group count and the valid response denominator."
    if (q == "q37") denom_note <- paste(denom_note,
      "Here, unavailable includes Not sure plus blank responses. Supplementary Table S12 reports those counts separately and also uses the all-answered denominator.")
    save_publication_table(publication_gt(denom, paste0("Question ", sub("q", "", q), ". Denominator audit"), denom_note),
      file.path(paths$html, "questions", paste0(toupper(q), "_denominators.html")))
    readr::write_csv(value_table, file.path(paths$tables, paste0("Question_", toupper(q), "_display.csv")))
    index[[length(index) + 1L]] <- data.frame(kind = "Question table", title = title, path = paste0("questions/",
      toupper(q), ".html"), source = paste0("../tables/Question_", toupper(q), "_display.csv"))
  }
  dplyr::bind_rows(index)
}

render_final_tables <- function(root = getwd()) {
  paths <- report_paths(root)
  build_policy_response_summary(paths)
  dir.create(file.path(paths$root, ".cache", "sass"), recursive = TRUE, showWarnings = FALSE)
  options(sass.cache = file.path(paths$root, ".cache", "sass"))
  dir.create(paths$html, recursive = TRUE, showWarnings = FALSE)
  files <- list.files(paths$tables, pattern = "\\.csv$", full.names = TRUE)
  stems <- tools::file_path_sans_ext(basename(files))
  skip <- grepl("_long$|^Question_Q|_manifest$", stems) | stems %in% c("all_response_distributions",
    "figure_table_crosswalk", "report_table_index")
  files <- files[!skip]
  previous_html <- list.files(file.path(paths$html, "tables"), pattern = "\\.html$", full.names = TRUE)
  generated_stems <- tools::file_path_sans_ext(basename(previous_html))
  remove <- grepl("^Question_Q|_manifest$", generated_stems) | generated_stems == "report_table_index"
  if (any(remove))
    unlink(previous_html[remove])
  index <- list()
  for (file in files) {
    stem <- tools::file_path_sans_ext(basename(file))
    data <- read_report_csv(file)
    if (stem %in% c("score_summary_by_income", "score_summary_by_cohort_income") && "scenario" %in%
      names(data))
      data <- data[data$scenario != "original_score", , drop = FALSE]
    if (!nrow(data))
      next
    title <- unname(table_display_titles[stem])
    if (is.na(title))
      title <- paste0(toupper(substr(stem, 1, 1)), gsub("_", " ", substr(stem, 2, nchar(stem))))
    group_col <- if ("characteristic" %in% names(data))
      "characteristic" else NULL
    row_col <- if ("category" %in% names(data) && !is.null(group_col))
      "category" else NULL
    out <- file.path(paths$html, "tables", paste0(stem, ".html"))
    display <- if (stem == "policy_response_denominators") policy_response_gt(data, title) else
      publication_gt(data, title, table_note(stem), group_col, row_col)
    save_publication_table(display, out)
    index[[length(index) + 1L]] <- data.frame(kind = if (stem == "Table1_demographics_wide")
      "Main table" else "Supplementary table", title = title, path = paste0("tables/", stem, ".html"), source = paste0("../tables/",
      stem, ".csv"))
  }
  index <- dplyr::bind_rows(dplyr::bind_rows(index), render_response_tables(paths))
  readr::write_csv(index, file.path(paths$tables, "report_table_index.csv"))
  invisible(index)
}
