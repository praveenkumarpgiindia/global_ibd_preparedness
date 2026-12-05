# Descriptive summaries and endpoints for the final FY2025 analysis.
IBD_COLORS <- list(blue = "#084C7F", mid = "#2E86C1", light = "#A9D6E5", grey = "#D9D9D9", orange = "#E67E22",
  light_orange = "#F4A261", red = "#B94718", teal = "#2A9D8F")

IBD_ACCESS_LEVELS <- c("No Access", "Limited Access", "Moderate Access", "Full Access")
IBD_COMFORT_LEVELS <- c("Very uncomfortable", "Uncomfortable", "Neutral", "Comfortable", "Very comfortable")
IBD_DELAY_LEVELS <- c("Less than 1 month", "1-6 months", "7-12 months", "1-2 years", "More than 2 years")
IBD_IMPACT_LEVELS <- c("No impact", "Minimal impact", "Moderate impact", "Significant impact", "Very significant impact")
IBD_SURGERY_LEVELS <- c("Both", "Laparoscopic/minimally invasive surgery", "Open surgery")
IBD_MULTISELECT <- c("q6", "q7", "q11", "q18", "q21", "q23", "q24", "q25", "q27", "q29", "q30", "q32",
  "q34", "q40", "q41")
IBD_RANK_PREFIX <- c("q13", "q15", "q16", "q19", "q20", "q35", "q39")
IBD_Q11_COMPOSITE <- "IBD nurse, IBD advanced practice provider, IBD physician assistant"
IBD_Q11_ORDER <- c("General dietician", "General Psychology services", "GI / IBD focused Radiologist",
  "GI/IBD-focused surgeon", "GI / IBD specific Histopathologist", IBD_Q11_COMPOSITE, "IBD Dietician",
  "IBD Pharmacist", "IBD Psychology services", "Stoma therapist/nurse")

display_label <- function(x) {
  x <- clean_text(x)
  nonempty <- nzchar(x)
  x[nonempty] <- paste0(toupper(substr(x[nonempty], 1, 1)), substr(x[nonempty], 2, nchar(x[nonempty])))
  for (abbr in c("ibd", "gi", "cme", "asuc", "ipaa", "mri", "ct")) {
    x <- stringr::str_replace_all(x, stringr::regex(paste0("\\b", abbr, "\\b"), ignore_case = TRUE),
      toupper(abbr))
  }
  x
}

split_multiselect_one <- function(value) {
  s <- clean_text(value)
  if (!nzchar(s))
    return(character())
  token <- "__NURSE_COMPOSITE__"
  s <- stringr::str_replace_all(s, stringr::fixed(IBD_Q11_COMPOSITE), token)
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  output <- character()
  buffer <- character()
  depth <- 0L
  flush_buffer <- function() {
    clean_text(paste0(buffer, collapse = ""))
  }
  for (character in chars) {
    if (character == "(")
      depth <- depth + 1L
    if (character == ")")
      depth <- max(0L, depth - 1L)
    if (character == "," && depth == 0L) {
      output <- c(output, flush_buffer())
      buffer <- character()
    } else {
      buffer <- c(buffer, character)
    }
  }
  output <- c(output, flush_buffer())
  output <- output[nzchar(output)]
  output <- stringr::str_replace_all(output, stringr::fixed(token), IBD_Q11_COMPOSITE)
  unique(output)
}

split_multiselect <- function(x) {
  lapply(x, split_multiselect_one)
}

clean_ordinal <- function(x) {
  clean_text(stringr::str_replace(as.character(x), "\\s*\\(.*$", ""))
}

map_access <- function(x) {
  s <- stringr::str_to_lower(clean_ordinal(x))
  dplyr::case_when(stringr::str_detect(s, "^no access") ~ "No Access", stringr::str_detect(s, "^limited access") ~
    "Limited Access", stringr::str_detect(s, "^moderate access") ~ "Moderate Access", stringr::str_detect(s,
    "^full access") ~ "Full Access", TRUE ~ NA_character_)
}

map_surgery <- function(x) {
  s <- clean_text(x)
  dplyr::case_when(!nzchar(s) ~ NA_character_, stringr::str_detect(s, stringr::regex("Both|,", ignore_case = TRUE)) ~
    "Both", stringr::str_detect(s, stringr::regex("^Open", ignore_case = TRUE)) ~ "Open surgery",
    stringr::str_detect(s, stringr::regex("^Laparoscopic|minimally", ignore_case = TRUE)) ~ "Laparoscopic/minimally invasive surgery",
    TRUE ~ NA_character_)
}

map_ordered_label <- function(x, levels) {
  s <- clean_ordinal(x)
  lower <- stringr::str_to_lower(s)
  lookup <- stats::setNames(levels, stringr::str_to_lower(levels))
  unname(lookup[lower])
}

question_label_lookup <- function(metadata) {
  parts <- stringr::str_split_fixed(metadata$question_text, stringr::fixed(" - "), 2)
  labels <- ifelse(nzchar(parts[, 2]), parts[, 2], parts[, 1])
  generic <- stringr::str_to_lower(clean_text(labels)) %in% c("selected choice", "select all that apply",
    "list of countries")
  labels[generic] <- parts[generic, 1]
  labels <- display_label(labels)
  labels[metadata$variable == "q12_9"] <- "Thiopurine pharmacogenomic testing (NUDT15 and TPMT)"
  stats::setNames(labels, metadata$variable)
}

group_values <- function(df, group_col) {
  if (group_col == "income_fy2025")
    return(income_levels)
  sort(setdiff(unique(as.character(df[[group_col]])), c(NA, "", "Unclassified", "Unknown", "Not classified")))
}

categorical_summary <- function(df, variables, group_col, labels, label_overrides = NULL, transform = NULL,
  levels = NULL, panel = "") {
  rows <- list()
  groups <- group_values(df, group_col)
  for (variable in variables) {
    raw <- df[[variable]]
    values <- if (is.null(transform)) {
      out <- clean_text(raw)
      out[!nzchar(out)] <- NA_character_
      out
    } else {
      transform(raw)
    }
    categories <- levels %||% sort(unique(values[!is.na(values)]))
    item <- if (!is.null(label_overrides) && variable %in% names(label_overrides)) {
      unname(label_overrides[[variable]])
    } else if (variable %in% names(labels)) {
      unname(labels[[variable]])
    } else {
      variable
    }
    for (group in groups) {
      mask <- as.character(df[[group_col]]) == group
      group_values_vector <- values[mask]
      group_n <- sum(mask)
      denominator <- sum(!is.na(group_values_vector))
      missing_n <- sum(clean_text(raw[mask]) == "")
      invalid_n <- group_n - denominator - missing_n
      for (category in categories) {
        count <- sum(group_values_vector == category, na.rm = TRUE)
        rows[[length(rows) + 1L]] <- data.frame(classification = group_col, group = group, variable = variable,
          item = item, category = category, n = count, denominator = denominator, group_n = group_n,
          missing_n = missing_n, invalid_n = invalid_n, pct = if (denominator)
          count/denominator else NA_real_, panel = panel, stringsAsFactors = FALSE)
      }
    }
  }
  dplyr::bind_rows(rows)
}

multiselect_summary <- function(df, variable, group_col, exclude_other = FALSE, order = NULL) {
  choices <- split_multiselect(df[[variable]])
  items <- sort(unique(unlist(choices, use.names = FALSE)))
  if (exclude_other) {
    items <- items[!stringr::str_detect(items, stringr::regex("^others?\\s*\\(please specify\\)\\.?$",
      ignore_case = TRUE))]
  }
  if (!is.null(order))
    items <- c(intersect(order, items), setdiff(items, order))
  rows <- list()
  for (item in items) {
    for (group in group_values(df, group_col)) {
      mask <- as.character(df[[group_col]]) == group
      selected <- choices[mask]
      valid <- sum(lengths(selected) > 0L)
      count <- sum(vapply(selected, function(x) item %in% x, logical(1)))
      group_n <- sum(mask)
      for (category in c("Yes", "No")) {
        value <- if (category == "Yes")
          count else valid - count
        rows[[length(rows) + 1L]] <- data.frame(classification = group_col, group = group, variable = variable,
          item = display_label(item), category = category, n = value, denominator = valid, group_n = group_n,
          missing_n = group_n - valid, invalid_n = 0L, pct = if (valid)
          value/valid else NA_real_, panel = "", stringsAsFactors = FALSE)
      }
    }
  }
  list(summary = dplyr::bind_rows(rows), choices = choices, items = items)
}

rank_summary <- function(df, prefix, group_col, labels, order = NULL, exclude_other = FALSE) {
  variables <- grep(paste0("^", prefix, "_[0-9]+$"), names(df), value = TRUE)
  max_rank <- length(variables)
  if (exclude_other) {
    variables <- variables[!stringr::str_detect(labels[variables], stringr::regex("^others?\\s*\\(",
      ignore_case = TRUE))]
  }
  if (!is.null(order))
    variables <- c(intersect(order, variables), setdiff(variables, order))
  rows <- list()
  for (variable in variables) {
    numeric_value <- suppressWarnings(as.numeric(df[[variable]]))
    valid <- !is.na(numeric_value) & numeric_value >= 1 & numeric_value <= max_rank & numeric_value ==
      round(numeric_value)
    for (group in group_values(df, group_col)) {
      mask <- as.character(df[[group_col]]) == group
      group_n <- sum(mask)
      denominator <- sum(valid & mask)
      count <- sum(valid & mask & numeric_value == 1)
      missing_n <- sum(clean_text(df[[variable]][mask]) == "")
      rows[[length(rows) + 1L]] <- data.frame(classification = group_col, group = group, variable = variable,
        item = labels[[variable]] %||% variable, category = "Ranked #1", n = count, denominator = denominator,
        group_n = group_n, missing_n = missing_n, invalid_n = group_n - denominator - missing_n,
        pct = if (denominator)
          count/denominator else NA_real_, panel = "", stringsAsFactors = FALSE)
    }
  }
  dplyr::bind_rows(rows)
}

make_table1 <- function(df, group_col, labels) {
  table1_names <- c(q2 = "Sex / gender", q4 = "Current profession", q5 = "Years of professional experience",
    q6 = "Primary healthcare setting (multiple responses)", q7 = "IBD clinics / facilities available (multiple responses)",
    q8 = "IBD-related proportion of practice (%)", q9_1 = "Total IBD patients treated monthly at facility",
    q9_2 = "New IBD patients treated monthly at facility")
  table1_order <- list(q2 = c("Male", "Female", "Prefer to self-describe", "Prefer not to say"), q4 = c("General Gastroenterologist",
    "IBD physician (has received training specific to IBD)", "Primary care physician (e.g., Internal Medicine, Family medicine)",
    "Colorectal surgeon", "IBD nurse /IBD nurse practitioner", "General surgeon/GI surgeon"), q5 = c("0-5 years",
    "6-10 years", "11-20 years", "> 20 years"), q8 = c("1-25", "26-50", "51-75", "76-100"), q9_1 = c("Less than 10",
    "10-25", "26-50", "50-100", ">100"), q9_2 = c("Less than 10", "10-25", "26-50", "50-100", ">100"))
  groups <- c("Overall", group_values(df, group_col))
  rows <- list()
  for (group in groups) {
    sub <- if (group == "Overall") {
      df[as.character(df[[group_col]]) %in% group_values(df, group_col), , drop = FALSE]
    } else {
      df[as.character(df[[group_col]]) == group, , drop = FALSE]
    }
    rows[[length(rows) + 1L]] <- data.frame(characteristic = "Respondents", category = "N", group = group,
      n = nrow(sub), denominator = nrow(sub), value = format(nrow(sub), big.mark = ","), stringsAsFactors = FALSE)
    age <- suppressWarnings(as.numeric(sub$q1))
    age_n <- sum(!is.na(age))
    rows[[length(rows) + 1L]] <- data.frame(characteristic = "Age, years", category = c("Mean (SD)",
      "Median (IQR)", "Missing / nonnumeric"), group = group, n = c(age_n, age_n, nrow(sub) - age_n),
      denominator = nrow(sub), value = c(sprintf("%.1f (%.1f)", mean(age, na.rm = TRUE), stats::sd(age,
        na.rm = TRUE)), sprintf("%.1f (%.1f–%.1f)", stats::median(age, na.rm = TRUE), stats::quantile(age,
        0.25, na.rm = TRUE), stats::quantile(age, 0.75, na.rm = TRUE)), sprintf("%d (%.1f%%)",
        nrow(sub) - age_n, 100 * (nrow(sub) - age_n)/nrow(sub))), stringsAsFactors = FALSE)
    for (variable in names(table1_names)) {
      value <- clean_text(sub[[variable]])
      valid <- sum(nzchar(value))
      if (variable %in% IBD_MULTISELECT) {
        choices <- split_multiselect(value)
        all_choices <- split_multiselect(df[[variable]])
        categories <- sort(unique(unlist(all_choices, use.names = FALSE)))
        if (variable == "q6") {
          ordering <- function(x) {
          lower <- stringr::str_to_lower(x)
          dplyr::case_when(stringr::str_starts(lower, "academic") ~ 0, stringr::str_starts(lower,
            "non-academic") ~ 1, stringr::str_starts(lower, "private") ~ 2, stringr::str_starts(lower,
            "government") ~ 3, TRUE ~ 4)
          }
          categories <- categories[order(ordering(categories), categories)]
        }
        if (variable == "q7") {
          ordering <- function(x) {
          lower <- stringr::str_to_lower(x)
          dplyr::case_when(stringr::str_starts(lower, "general gastro") ~ 0, stringr::str_starts(lower,
            "separate ibd") ~ 1, stringr::str_starts(lower, "general medicine") ~ 2, TRUE ~
            3)
          }
          categories <- categories[order(ordering(categories), categories)]
        }
        counts <- vapply(categories, function(category) sum(vapply(choices, function(x) category %in%
          x, logical(1))), integer(1))
      } else {
        observed <- sort(unique(clean_text(df[[variable]])))
        observed <- observed[nzchar(observed)]
        categories <- c(intersect(table1_order[[variable]] %||% character(), observed), setdiff(observed,
          table1_order[[variable]] %||% character()))
        counts <- vapply(categories, function(category) sum(value == category), integer(1))
      }
      for (index in seq_along(categories)) {
        count <- counts[[index]]
        rows[[length(rows) + 1L]] <- data.frame(characteristic = unname(table1_names[[variable]]),
          category = categories[[index]], group = group, n = count, denominator = valid, value = if (valid)
          sprintf("%s (%.1f%%)", format(count, big.mark = ","), 100 * count/valid) else "NA", stringsAsFactors = FALSE)
      }
      missing <- nrow(sub) - valid
      rows[[length(rows) + 1L]] <- data.frame(characteristic = unname(table1_names[[variable]]),
        category = "Missing", group = group, n = missing, denominator = nrow(sub), value = if (nrow(sub))
          sprintf("%s (%.1f%%)", format(missing, big.mark = ","), 100 * missing/nrow(sub)) else "NA", stringsAsFactors = FALSE)
    }
  }
  long <- dplyr::bind_rows(rows)
  overall_rows <- long[long$group == "Overall", c("characteristic", "category")]
  wide <- tidyr::pivot_wider(dplyr::select(long, characteristic, category, group, value), names_from = group,
    values_from = value)
  wide$key <- paste(wide$characteristic, wide$category, sep = "\r")
  desired <- unique(paste(overall_rows$characteristic, overall_rows$category, sep = "\r"))
  wide <- wide[match(desired, wide$key), , drop = FALSE]
  wide$key <- NULL
  list(long = long, wide = wide)
}

all_response_distributions <- function(df, group_col, labels) {
  variables <- grep("^q[0-9]+(?:_[0-9]+)?$", names(df), value = TRUE)
  variables <- setdiff(variables, c("q1", "q3", "q53"))
  frames <- vector("list", length(variables))
  for (index in seq_along(variables)) {
    variable <- variables[[index]]
    if (variable %in% IBD_MULTISELECT) {
      out <- multiselect_summary(df, variable, group_col)$summary
      out$response_type <- "Multiselect"
    } else {
      out <- categorical_summary(df, variable, group_col, labels)
      out$response_type <- if (any(startsWith(variable, paste0(IBD_RANK_PREFIX, "_")))) {
        "Rank"
      } else {
        "Categorical"
      }
    }
    frames[[index]] <- out
  }
  dplyr::bind_rows(frames)
}

add_binary_endpoint <- function(endpoint_list, df, variable, item, outcome, family, primary_domain = FALSE) {
  base_cols <- intersect(c("analysis_id", "resolved_iso3", "mapped_country", "income_fy2025", "q4"),
    names(df))
  z <- df[base_cols]
  names(z)[names(z) == "resolved_iso3"] <- "country_code"
  z$variable <- variable
  z$item <- item
  z$family <- family
  z$outcome <- outcome
  z$primary_domain <- primary_domain
  endpoint_list[[length(endpoint_list) + 1L]] <- z
  endpoint_list
}

build_binary_endpoints <- function(df, labels) {
  endpoints <- list()
  for (variable in intersect(IBD_MULTISELECT, names(df))) {
    choices <- split_multiselect(df[[variable]])
    items <- sort(unique(unlist(choices, use.names = FALSE)))
    answered <- lengths(choices) > 0L
    index <- 0L
    for (item in items) {
      if (stringr::str_detect(item, stringr::regex("^others?\\s*\\(", ignore_case = TRUE)))
        next
      index <- index + 1L
      outcome <- as.numeric(vapply(choices, function(x) item %in% x, logical(1)))
      outcome[!answered] <- NA_real_
      endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__selection_", index),
        display_label(item), outcome, variable, variable == "q11")
    }
  }
  for (prefix in c("q12", "q17")) {
    last <- if (prefix == "q12")
      9L else 20L
    for (index in seq_len(last)) {
      variable <- paste0(prefix, "_", index)
      access <- map_access(df[[variable]])
      outcome <- as.numeric(access %in% c("Full Access", "Moderate Access"))
      outcome[is.na(access)] <- NA_real_
      endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__full_or_moderate"), paste0(labels[[variable]],
        " — full/moderate access"), outcome, prefix, TRUE)
      full <- as.numeric(access == "Full Access")
      full[is.na(access)] <- NA_real_
      endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__full"), paste0(labels[[variable]],
        " — full access"), full, paste0(prefix, "_full"), FALSE)
    }
  }
  for (index in 1:4) {
    variable <- paste0("q14_", index)
    delay <- map_ordered_label(df[[variable]], IBD_DELAY_LEVELS)
    valid <- !is.na(delay) & delay != "Not sure"
    outcome <- as.numeric(delay %in% c("7-12 months", "1-2 years", "More than 2 years"))
    outcome[!valid] <- NA_real_
    endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__over6m"), paste0(labels[[variable]],
      " — delay >6 months"), outcome, "q14", TRUE)
  }
  for (index in 1:5) {
    variable <- paste0("q10_", index)
    comfort <- map_ordered_label(df[[variable]], IBD_COMFORT_LEVELS)
    outcome <- as.numeric(comfort %in% c("Comfortable", "Very comfortable"))
    outcome[is.na(comfort)] <- NA_real_
    endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__comfortable"), paste0(labels[[variable]],
      " — comfortable/very comfortable"), outcome, "q10", TRUE)
  }
  for (index in 1:8) {
    variable <- paste0("q38_", index)
    impact <- map_ordered_label(df[[variable]], IBD_IMPACT_LEVELS)
    outcome <- as.numeric(impact %in% c("Significant impact", "Very significant impact"))
    outcome[is.na(impact)] <- NA_real_
    endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__significant"), paste0(labels[[variable]],
      " — significant/very significant impact"), outcome, "q38", TRUE)
  }
  surgery <- map_surgery(df$q28)
  outcome <- as.numeric(surgery %in% c("Both", "Laparoscopic/minimally invasive surgery"))
  outcome[is.na(surgery)] <- NA_real_
  endpoints <- add_binary_endpoint(endpoints, df, "q28__laparoscopic", "Laparoscopic/minimally invasive surgery available, including both approaches",
    outcome, "q28", TRUE)
  for (prefix in IBD_RANK_PREFIX) {
    variables <- grep(paste0("^", prefix, "_[0-9]+$"), names(df), value = TRUE)
    for (variable in variables) {
      rank <- suppressWarnings(as.numeric(df[[variable]]))
      valid <- !is.na(rank) & rank >= 1 & rank <= length(variables) & rank == round(rank)
      outcome <- as.numeric(rank == 1)
      outcome[!valid] <- NA_real_
      endpoints <- add_binary_endpoint(endpoints, df, paste0(variable, "__rank1"), paste0(labels[[variable]],
        " — ranked #1"), outcome, prefix, FALSE)
    }
  }
  dplyr::bind_rows(endpoints)
}

build_figure_data <- function(df, scores, labels, group_col = "income_fy2025") {
  figure_data <- list()
  q11 <- multiselect_summary(df, "q11", group_col, order = IBD_Q11_ORDER)$summary
  figure_data$Figure_2a_Multidisciplinary_Access <- q11

  q12_labels <- stats::setNames(labels[paste0("q12_", 1:9)], paste0("q12_", 1:9))
  q12_labels[["q12_6"]] <- "MRI"
  q12_labels[["q12_7"]] <- "CT scan"
  q12_labels[["q12_9"]] <- "Thiopurine pharmacogenomic testing (NUDT15 and TPMT)"
  figure_data$Figure_2b_Diagnostic_Access <- categorical_summary(df, names(q12_labels), group_col,
    labels, q12_labels, transform = map_access, levels = IBD_ACCESS_LEVELS)

  figure_data$Figure_3a_Diagnostic_Delays <- categorical_summary(df, paste0("q14_", c(3, 1, 2, 4)),
    group_col, labels, transform = function(x) map_ordered_label(x, IBD_DELAY_LEVELS), levels = IBD_DELAY_LEVELS)
  crohn <- rank_summary(df, "q15", group_col, labels, paste0("q15_", c(1, 3, 5, 2, 6, 10, 7, 4, 9,
    8)))
  crohn$panel <- "Crohn’s disease"
  uc <- rank_summary(df, "q16", group_col, labels, paste0("q16_", c(2, 6, 8, 3, 1, 4, 5, 7)))
  uc$panel <- "Ulcerative colitis"
  figure_data$Figure_3b_Misdiagnosis <- dplyr::bind_rows(crohn, uc)

  figure_data$Figure_4_Therapy_Access <- categorical_summary(df, paste0("q17_", 1:20), group_col, labels,
    transform = map_access, levels = IBD_ACCESS_LEVELS)
  q27 <- multiselect_summary(df, "q27", group_col, exclude_other = TRUE)$summary
  q27 <- q27[q27$category == "Yes", , drop = FALSE]
  q27$panel <- "Surgical procedures available"
  q28 <- categorical_summary(df, "q28", group_col, labels, c(q28 = "Surgical approach"), transform = map_surgery,
    levels = IBD_SURGERY_LEVELS, panel = "Surgical approach available")
  figure_data$Figure_5_Surgical_Capacity <- dplyr::bind_rows(q27, q28)

  figure_data$Supplementary_Figure_1_Comfort_Difficult_IBD <- categorical_summary(df, paste0("q10_",
    1:5), group_col, labels, transform = function(x) map_ordered_label(x, IBD_COMFORT_LEVELS), levels = IBD_COMFORT_LEVELS)
  q29 <- multiselect_summary(df, "q29", group_col, exclude_other = TRUE)$summary
  q29 <- q29[q29$category == "Yes", , drop = FALSE]
  q29$panel <- "Education and training opportunities"
  q30 <- multiselect_summary(df, "q30", group_col, exclude_other = TRUE)$summary
  q30 <- q30[q30$category == "Yes", , drop = FALSE]
  q30$panel <- "Barriers to accessing educational resources"
  figure_data$Supplementary_Figure_2_Education_Training <- dplyr::bind_rows(q29, q30)
  q34 <- multiselect_summary(df, "q34", group_col)$summary
  q34 <- q34[q34$category == "Yes", , drop = FALSE]
  q34$panel <- "Research participation"
  q35 <- rank_summary(df, "q35", group_col, labels)
  q35$panel <- "Highest-priority research gaps"
  figure_data$Supplementary_Figure_3_Research_Participation_and_Gaps <- dplyr::bind_rows(q34, q35)
  q38 <- categorical_summary(df, paste0("q38_", 1:8), group_col, labels, transform = function(x) map_ordered_label(x,
    IBD_IMPACT_LEVELS), levels = IBD_IMPACT_LEVELS, panel = "Policy and sociocultural factors")
  q39 <- rank_summary(df, "q39", group_col, labels, paste0("q39_", 1:10), exclude_other = TRUE)
  q39$panel <- "Drivers of inequitable IBD care"
  figure_data$Supplementary_Figure_4_Policy_Sociocultural <- dplyr::bind_rows(q38, q39)

  score_df <- scores |>
    dplyr::filter(!is.na(main_score)) |>
    dplyr::mutate(group = as.character(.data[[group_col]]))
  figure_data$Figure_6_Continuous_Preparedness <- score_df |>
    dplyr::group_by(group) |>
    dplyr::summarise(grouping = group_col, n = dplyr::n(), countries = dplyr::n_distinct(mapped_country),
      mean = mean(main_score), SD = stats::sd(main_score), median = stats::median(main_score),
      Q1 = stats::quantile(main_score, 0.25), Q3 = stats::quantile(main_score, 0.75), minimum = min(main_score),
      maximum = max(main_score), .groups = "drop") |>
    dplyr::select(grouping, group, dplyr::everything())
  figure_data$Supplementary_Figure_5_Preparedness_Distribution <- score_df |>
    dplyr::count(group, score = main_score, name = "frequency") |>
    dplyr::arrange(factor(group, levels = income_levels), score) |>
    dplyr::group_by(group) |>
    dplyr::mutate(cumulative_n = cumsum(frequency), denominator = sum(frequency), cumulative_percent = 100 *
      cumulative_n/denominator) |>
    dplyr::ungroup()

  figure_data
}

