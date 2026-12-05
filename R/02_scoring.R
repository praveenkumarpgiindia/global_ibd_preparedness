DOMAIN_NAMES <- c(q10 = "Clinical comfort", q12 = "Diagnostic access", q14 = "Care delay", q17 = "Therapy access",
  q22 = "Insurance/reimbursement difficulty", q26 = "Surgical availability", q31 = "Training capacity",
  q33 = "Guideline applicability", q37 = "Policy infrastructure", q38 = "Sociocultural barriers")
DOMAIN_COUNTS <- c(q10 = 5, q12 = 9, q14 = 4, q17 = 20, q22 = 1, q26 = 5, q31 = 10, q33 = 7, q37 = 12,
  q38 = 8)

# Questionnaire response order for the scoring dictionary; this does not alter scores.
SCORE_RESPONSE_ORDER <- list(
  q10 = c("very uncomfortable", "uncomfortable", "neutral", "comfortable", "very comfortable"),
  q12 = c("no access", "limited access", "moderate access", "full access"),
  q14 = c("less than 1 month", "1-6 months", "7-12 months", "1-2 years", "more than 2 years", "not sure"),
  q17 = c("no access", "limited access", "moderate access", "full access"),
  q22 = c("nearly impossible", "very difficult", "difficult", "neutral", "easy", "very easy", "not relevant in my region"),
  q26 = c("not available", "limited availability", "readily available"),
  q31 = c("not addressed at all", "poorly addressed", "moderately addressed", "well addressed", "fully addressed"),
  q33 = c("not applicable", "partially applicable", "mostly applicable"),
  q37 = c("yes", "no", "not sure"),
  q38 = c("no impact", "minimal impact", "moderate impact", "significant impact", "very significant impact")
)

ordered_score_responses <- function(x, q) {
  values <- unique(x[!is.na(x)])
  key <- tolower(trimws(sub("[:(].*$", "", values)))
  rank <- match(key, SCORE_RESPONSE_ORDER[[q]])
  values[order(rank, seq_along(values), na.last = TRUE)]
}

score_value <- function(x, q, original = FALSE) {
  s <- tolower(trimws(x))
  out <- rep(NA_real_, length(x))
  if (q == "q10") {
    out[s %in% c("very uncomfortable", "uncomfortable")] <- 0
    out[s %in% "neutral"] <- 1
    out[s %in% c("comfortable", "very comfortable")] <- 2
  }
  if (q %in% c("q12", "q17")) {
    out[grepl("^no access", s)] <- 0
    out[grepl("^limited access", s)] <- if (original)
      1 else 2/3
    out[grepl("^moderate access", s)] <- if (original)
      1 else 4/3
    out[grepl("^full access", s)] <- 2
  }
  if (q == "q14") {
    out[s %in% c("less than 1 month", "1-6 months")] <- 2
    out[s %in% "7-12 months"] <- 1
    out[s %in% c("1-2 years", "more than 2 years")] <- 0
    if (original)
      out[s %in% "not sure"] <- 0
  }
  if (q == "q22") {
    out[grepl("^(nearly impossible|very difficult|difficult)", s)] <- 0
    out[grepl("^neutral", s)] <- 1
    out[grepl("^(very easy|easy)", s)] <- 2
    if (original)
      out[grepl("^not relevant", s)] <- 1
  }
  if (q == "q26") {
    out[grepl("^not available", s)] <- 0
    out[grepl("^limited availability", s)] <- 1
    out[grepl("^readily available", s)] <- 2
  }
  if (q == "q31") {
    out[grepl("^(not addressed|poorly addressed)", s)] <- 0
    out[grepl("^moderately addressed", s)] <- 1
    out[grepl("^(well addressed|fully addressed)", s)] <- 2
  }
  if (q == "q33") {
    out[s %in% "not applicable"] <- 0
    out[s %in% "partially applicable"] <- 1
    out[s %in% "mostly applicable"] <- 2
  }
  if (q == "q37") {
    out[s %in% "yes"] <- 2
    out[s %in% "no"] <- if (original)
      1 else 0
    if (original)
      out[s %in% "not sure"] <- 1
  }
  if (q == "q38") {
    out[grepl("^(no impact|minimal impact)", s)] <- 2
    out[grepl("^moderate impact", s)] <- 1
    out[grepl("^(significant impact|very significant impact)", s)] <- 0
  }
  out[is.na(x)] <- NA_real_
  out
}
build_scores <- function(d, metadata) {
  cols <- lapply(names(DOMAIN_COUNTS), function(q) if (q == "q22")
    q else paste0(q, "_", seq_len(DOMAIN_COUNTS[q])))
  names(cols) <- names(DOMAIN_COUNTS)
  item_names <- unlist(cols, use.names = FALSE)
  stopifnot(length(item_names) == 81)
  items <- as.data.frame(setNames(lapply(item_names, function(v) score_value(d[[v]], sub("_[0-9]+$",
    "", v))), item_names))
  old_names <- c(item_names, paste0("q17_", 21:23))
  old <- as.data.frame(setNames(lapply(old_names, function(v) score_value(d[[v]], sub("_[0-9]+$", "",
    v), TRUE)), old_names))
  domains <- as.data.frame(setNames(lapply(cols, function(v) row_mean_or_na(items[v])), names(cols)))
  scores <- d[c("analysis_id", "mapped_country", "resolved_iso3", "income_fy2025")]
  scores$original_score <- row_mean_or_na(old)
  scores$main_score <- row_mean_or_na(items)
  scores$equal_domain_score <- row_mean_or_na(domains)
  scores$n_items <- rowSums(!is.na(items))
  scores$n_domains <- rowSums(!is.na(domains))
  scores$seven_domain_score <- scores$equal_domain_score
  scores$seven_domain_score[scores$n_domains < 7] <- NA_real_
  scores$half_items_score <- scores$main_score
  scores$half_items_score[scores$n_items < 41] <- NA_real_
  cutoff <- median(scores$main_score, na.rm = TRUE)
  scores$median_group <- ifelse(is.na(scores$main_score), NA, ifelse(scores$main_score >= cutoff, "At or above median",
    "Below median"))
  wr(data.frame(median_cutoff = cutoff, rule = "At or above pooled median versus below pooled median; descriptive only"),
    "median_definition")
  wr(scores, "scores", "data")
  wr(cbind(analysis_id = d$analysis_id, items), "scored_items", "data")
  wr(cbind(analysis_id = d$analysis_id, domains), "domain_scores", "data")
  dictionary_names <- unlist(lapply(names(cols), function(q) if (q == "q17")
    c(cols[[q]], paste0("q17_", 21:23)) else cols[[q]]), use.names = FALSE)
  dictionary <- do.call(rbind, lapply(dictionary_names, function(v) {
    q <- sub("_[0-9]+$", "", v)
    vals <- ordered_score_responses(d[[v]], q)
    data.frame(variable = v, item = metadata$item_label[match(v, metadata$variable)], domain = unname(DOMAIN_NAMES[q]),
      response = vals, score = if (v %in% item_names)
        score_value(vals, q) else NA_real_, included_in_score = v %in% item_names, original_score = score_value(vals,
        q, TRUE), stringsAsFactors = FALSE)
  }))
  wr(dictionary, "scoring_dictionary")
  wr(data.frame(domain = names(cols), domain_name = unname(DOMAIN_NAMES), specified_items = unname(DOMAIN_COUNTS),
    minimum_valid_items_for_domain = 1), "domain_definitions")
  def <- data.frame(scenario = c("main_score", "equal_domain_score", "seven_domain_score", "half_items_score"),
    description = c("Mean of available scored items; at least one valid item", "Mean of available domain means; at least one computable domain",
      "Mean of available domain means; at least seven of ten domains", "Mean of available scored items; at least 41 of 81 items"),
    role = c("Main", "Supplement A", "Supplement B", "Supplement C"))
  wr(def, "score_scenarios")
  unmatched <- dictionary[is.na(dictionary$score) & dictionary$included_in_score & !tolower(dictionary$response) %in%
    c("not sure", "not relevant in my region"), ]
  wr(unmatched, "unrecognised_score_responses", "validation")
  stopifnot(nrow(unmatched) == 0, sum(!is.na(scores$original_score)) == 2493, all(is.na(as.matrix(items)) |
    as.matrix(items) >= 0 & as.matrix(items) <= 2))
  list(scores = scores, items = items, domains = domains, old = old, cols = cols)
}
