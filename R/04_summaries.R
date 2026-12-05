summarise_final <- function(d, z, metadata) {
  s <- z$scores
  items <- z$items
  domains <- z$domains
  scenarios <- c("original_score", "main_score", "equal_domain_score", "seven_domain_score", "half_items_score")
  summaries <- list()
  coverage <- list()
  selection <- list()
  composition <- list()
  dist <- list()
  impact <- list()
  for (sc in scenarios) for (g in c("Overall", INCOME_LEVELS)) {
    ii <- if (g == "Overall")
      seq_len(nrow(d)) else which(d$income_fy2025 == g)
    y <- s[[sc]][ii]
    a <- as.data.frame(as.list(safe_summary(y)))
    summaries[[length(summaries) + 1]] <- cbind(scenario = sc, income = g, total_n = length(ii),
      countries = length(unique(d$mapped_country[ii[!is.na(y)]])), available_pct = 100 * sum(!is.na(y))/length(ii),
      a)
  }
  wr(dplyr::bind_rows(summaries), "score_summary_by_income")
  for (g in c("Overall", INCOME_LEVELS)) for (v in c("n_items", "n_domains")) {
    ii <- if (g == "Overall")
      seq_len(nrow(d)) else which(d$income_fy2025 == g)
    x <- s[[v]][ii]
    pos <- x[x > 0]
    coverage[[length(coverage) + 1]] <- cbind(income = g, measure = v, zero = sum(x == 0), one_valid = sum(x ==
      1), positive_below_half = if (v == "n_items")
      sum(x > 0 & x < 41) else NA, min_positive = if (length(pos))
      min(pos) else NA, median_positive = if (length(pos))
      median(pos) else NA, q1_positive = if (length(pos))
      unname(quantile(pos, 0.25)) else NA, q3_positive = if (length(pos))
      unname(quantile(pos, 0.75)) else NA, as.data.frame(as.list(safe_summary(x))))
  }
  wr(dplyr::bind_rows(coverage), "contributing_item_domain_counts")
  for (sc in scenarios[-1]) {
    groups <- list(income_fy2025 = d$income_fy2025, profession = d$q4)
    settings <- sort(unique(unlist(split_multiselect(d$q6))))
    for (setting in settings) groups[[paste0("setting: ", setting)]] <- ifelse(vapply(split_multiselect(d$q6),
      function(x) setting %in% x, logical(1)), "Selected", "Not selected")
    for (v in names(groups)) for (cat in unique(groups[[v]])) {
      ii <- which(groups[[v]] == cat)
      x <- s[[sc]][ii]
      selection[[length(selection) + 1]] <- data.frame(scenario = sc, variable = v, category = cat,
        total_n = length(ii), available = sum(!is.na(x)), unavailable = sum(is.na(x)), available_pct = 100 *
          mean(!is.na(x)))
    }
    for (inc in c(TRUE, FALSE)) {
      ii <- which(!is.na(s[[sc]]) == inc)
      for (v in c("income_fy2025", "q4")) for (cat in unique(d[[v]])) {
        n <- sum(d[[v]][ii] == cat, na.rm = TRUE)
        composition[[length(composition) + 1]] <- data.frame(scenario = sc, score_available = inc,
          characteristic = v, category = cat, n = n, denominator = length(ii), pct = 100 * n/length(ii))
      }
      for (setting in settings) {
        n <- sum(vapply(split_multiselect(d$q6[ii]), function(x) setting %in% x, logical(1)))
        composition[[length(composition) + 1]] <- data.frame(scenario = sc, score_available = inc,
          characteristic = "q6", category = setting, n = n, denominator = length(ii), pct = 100 *
          n/length(ii))
      }
      dist[[length(dist) + 1]] <- cbind(scenario = sc, eligible_for_scenario = inc, as.data.frame(as.list(safe_summary(s$main_score[ii]))))
    }
  }
  wr(dplyr::bind_rows(selection), "score_selection_by_profession_income_setting")
  wr(dplyr::bind_rows(composition), "score_available_unavailable_composition")
  wr(dplyr::bind_rows(dist), "main_score_distribution_by_sensitivity_eligibility")
  for (g in c("Overall", INCOME_LEVELS)) {
    ii <- if (g == "Overall")
      seq_len(nrow(d)) else which(d$income_fy2025 == g)
    ok <- ii[!is.na(s$original_score[ii]) & !is.na(s$main_score[ii])]
    delta <- s$main_score[ok] - s$original_score[ok]
    impact[[length(impact) + 1]] <- data.frame(income = g, n_paired = length(ok), original_available = sum(!is.na(s$original_score[ii])),
      final_available = sum(!is.na(s$main_score[ii])), mean_original_same_people = mean(s$original_score[ok]),
      mean_final_same_people = mean(s$main_score[ok]), mean_change = mean(delta), median_change = median(delta),
      min_change = min(delta), max_change = max(delta), pearson_r = cor(s$original_score[ok], s$main_score[ok]),
      spearman_r = cor(s$original_score[ok], s$main_score[ok], method = "spearman"))
  }
  wr(dplyr::bind_rows(impact), "score_impact")
  alpha <- function(x, label) {
    x <- as.matrix(x[complete.cases(x), , drop = FALSE])
    k <- ncol(x)
    a <- if (nrow(x) > 1 && k > 1 && var(rowSums(x)) > 0)
      k/(k - 1) * (1 - sum(apply(x, 2, var))/var(rowSums(x))) else NA_real_
    data.frame(scale = label, n_complete = nrow(x), items = k, alpha = a, method = "Raw Cronbach alpha; listwise complete observations; descriptive internal consistency, not validation")
  }
  aa <- list(alpha(items, "81 final items"), alpha(domains, "10 available-item domain means"))
  for (q in names(z$cols)) aa[[length(aa) + 1]] <- alpha(items[z$cols[[q]]], DOMAIN_NAMES[q])
  wr(dplyr::bind_rows(aa), "internal_consistency")
  country <- dplyr::bind_cols(d[c("mapped_country", "resolved_iso3", "income_fy2025")], s[c("main_score",
    "equal_domain_score", "seven_domain_score", "half_items_score")]) |>
    dplyr::group_by(mapped_country, resolved_iso3, income_fy2025) |>
    dplyr::summarise(included_in_analysis_n = dplyr::n(), score_available_n = sum(!is.na(main_score)),
      score_available_pct = 100 * mean(!is.na(main_score)), supp_A_n = sum(!is.na(equal_domain_score)),
      supp_B_n = sum(!is.na(seven_domain_score)), supp_C_n = sum(!is.na(half_items_score)), .groups = "drop")
  wr(country, "country_coverage")
  # Excluded initial records have no assignable structured country. Missing cells are intentional:
  # zero would falsely attribute complete ascertainment to each country.
  completeness <- country
  completeness$excluded_initial_screen <- NA_integer_
  completeness$excluded_country_assignment <- NA_integer_
  flow <- readr::read_csv(file.path(PROJECT, "outputs", "tables", "participant_flow.csv"), show_col_types = FALSE)
  u <- completeness[1, , drop = FALSE]
  u[1, ] <- NA
  u$mapped_country <- "Unassigned country"
  u$income_fy2025 <- "Unassigned"
  u$included_in_analysis_n <- 0L
  u$score_available_n <- 0L
  u$supp_A_n <- 0L
  u$supp_B_n <- 0L
  u$supp_C_n <- 0L
  u$excluded_initial_screen <- flow$n[flow$stage == "Excluded at initial demographic screen"]
  u$excluded_country_assignment <- flow$n[flow$stage == "Structured country unavailable/unmatched"]
  tot <- u
  tot$mapped_country <- "Total"
  tot$income_fy2025 <- "All income groups"
  tot$included_in_analysis_n <- nrow(d)
  tot$score_available_n <- sum(!is.na(s$main_score))
  tot$score_available_pct <- 100 * mean(!is.na(s$main_score))
  tot$supp_A_n <- sum(!is.na(s$equal_domain_score))
  tot$supp_B_n <- sum(!is.na(s$seven_domain_score))
  tot$supp_C_n <- sum(!is.na(s$half_items_score))
  wr(dplyr::bind_rows(completeness, u, tot), "country_completeness")
  dc <- list()
  for (q in names(z$cols)) for (g in INCOME_LEVELS) {
    ii <- which(d$income_fy2025 == g)
    cnt <- rowSums(!is.na(items[ii, z$cols[[q]], drop = FALSE]))
    dc[[length(dc) + 1]] <- data.frame(domain = q, domain_name = DOMAIN_NAMES[q], income = g, n = length(ii),
      domain_available = sum(cnt > 0), available_pct = 100 * mean(cnt > 0), item_count = length(z$cols[[q]]),
      median_contributing = median(cnt), q1_contributing = unname(quantile(cnt, 0.25)), q3_contributing = unname(quantile(cnt,
        0.75)), mean_domain = mean(domains[[q]][ii], na.rm = TRUE))
  }
  wr(dplyr::bind_rows(dc), "domain_coverage_by_income")
  # Preserve raw data; derive known-response versions for descriptive denominators.
  desc <- d
  unknown <- list()
  for (v in grep("^q[0-9]+(?:_[0-9]+)?$", names(d), value = TRUE)) {
    uu <- !is.na(d[[v]]) & tolower(trimws(d[[v]])) == "not sure"
    if (v == "q22")
      uu <- uu | (!is.na(d[[v]]) & grepl("^not relevant", tolower(d[[v]])))
    if (any(uu)) {
      for (g in INCOME_LEVELS) {
        ii <- which(d$income_fy2025 == g)
        unknown[[length(unknown) + 1]] <- data.frame(variable = v, income = g, total = length(ii),
          raw_answered = sum(!is.na(d[[v]][ii])), excluded_unknown_or_not_relevant = sum(uu[ii]),
          valid_answered = sum(!is.na(d[[v]][ii]) & !uu[ii]))
      }
      desc[[v]][uu] <- NA_character_
    }
  }
  # A free-text uncertainty response does not negate other substantive selections.
  for (v in intersect(c("q18", "q24", "q25"), names(desc))) {
    txt <- grep(paste0("^", v, "_[0-9]+_text$"), names(desc), value = TRUE)
    if (!length(txt))
      next
    unsure <- Reduce(`|`, lapply(txt, function(t) !is.na(d[[t]]) & grepl("not sure", tolower(d[[t]]))))
    choices <- split_multiselect(d[[v]])
    only_other <- vapply(choices, function(x) length(x) > 0 && all(grepl("^other", tolower(x))),
      logical(1))
    desc[[v]][unsure & only_other] <- NA_character_
  }
  wr(desc, "descriptive_cohort", "data")
  wr(dplyr::bind_rows(unknown), "unknown_response_denominators")
  labels <- question_label_lookup(metadata)
  t1 <- make_table1(desc, "income_fy2025", labels)
  wr(t1$long, "Table1_demographics_long")
  wr(t1$wide, "Table1_demographics_wide")
  md <- desc[!is.na(s$median_group), ]
  md$median_group <- s$median_group[!is.na(s$median_group)]
  tm <- make_table1(md, "median_group", labels)
  wr(tm$long, "TableS_median_split_long")
  wr(tm$wide, "TableS_median_split_wide")
  wr(all_response_distributions(desc, "income_fy2025", labels), "all_response_distributions")
  ep <- build_binary_endpoints(desc, labels)
  # Policy availability is described and compared among known Yes/No responses.
  pe <- list()
  for (v in paste0("q37_", 1:12)) {
    y <- rep(NA_real_, nrow(d))
    y[tolower(d[[v]]) %in% "yes"] <- 1
    y[tolower(d[[v]]) %in% "no"] <- 0
    pe <- add_binary_endpoint(pe, desc, paste0(v, "__yes"), paste0(labels[v], " — policy/programme available"),
      y, "q37", FALSE)
  }
  ep <- dplyr::bind_rows(ep, dplyr::bind_rows(pe))
  wr(ep, "descriptive_binary_endpoints", "data")
  # Reviewer-response audit only: effects of excluding nonstandard Q17 rows.
  named <- rowSums(!is.na(d[paste0("q17_", 1:20)])) > 0
  catch <- rowSums(!is.na(d[paste0("q17_", 21:23)])) > 0
  fullall <- !is.na(d$q17_21) & grepl("^full access", tolower(d$q17_21))
  anyno <- rowSums(sapply(d[paste0("q17_", 1:20)], function(x) !is.na(x) & grepl("^no access", tolower(x)))) >
    0
  wr(data.frame(measure = c("Named therapy responses", "Catch-all responses", "Both", "Catch-all only",
    "Full on ALL row", "Full on ALL and No on a named therapy"), n = c(sum(named), sum(catch), sum(named &
    catch), sum(!named & catch), sum(fullall), sum(fullall & anyno))), "q17_response_audit", "validation")
  list(descriptive_cohort = desc, endpoints = ep)
}
