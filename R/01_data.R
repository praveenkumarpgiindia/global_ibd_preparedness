prepare_data <- function() {
  input <- Sys.getenv("IBD_RAW_CSV", file.path(PROJECT, "data_private", "raw_survey.csv"))
  if (!file.exists(input))
    stop("Original survey CSV missing. Set IBD_RAW_CSV or place data_private/raw_survey.csv.")
  raw <- readr::read_csv(input, col_names = FALSE, col_types = readr::cols(.default = readr::col_character()),
    name_repair = "minimal", show_col_types = FALSE, progress = FALSE)
  codes <- tolower(as.character(unlist(raw[1, ])))
  codes[is.na(codes) | codes == ""] <- "source_id"
  stopifnot(!anyDuplicated(codes))
  metadata <- data.frame(variable = codes, question_text = as.character(unlist(raw[2, ])), stringsAsFactors = FALSE)
  metadata$item_label <- stringr::str_trim(stringr::str_replace(metadata$question_text, "^.* - ", ""))
  d <- as.data.frame(raw[-(1:3), ])
  names(d) <- codes
  d[d == ""] <- NA_character_
  d$analysis_id <- seq_len(nrow(d))
  consent <- "I have read and understood the terms above and agree to participate in the survey."
  d$consented <- !is.na(d$qid65) & d$qid65 == consent
  d$initial_eligible <- d$consented & !is.na(d$q2) & nzchar(trimws(d$q2))
  # Retain the original structured-country selection rule; free-text country fields are not used.
  d$country_raw <- ifelse(!is.na(d$q3), d$q3, d$q53)
  mapping <- as.data.frame(rd(file.path(PROJECT, "reference", "country_mapping.csv")))
  mapping$country_norm <- normalize_country(mapping$COUNTRY_NAME)
  stopifnot(!anyDuplicated(mapping$country_norm))
  mi <- match(normalize_country(d$country_raw), mapping$country_norm)
  d$mapped_country <- mapping$COUNTRY_NAME[mi]
  d$resolved_iso3 <- mapping$COUNTRY_CODE[mi]
  d$resolved_iso3[d$resolved_iso3 == "KSV"] <- "XKX"
  aliases <- c(`Hong Kong SAR` = "HKG", `Viet Nam` = "VNM", `South Korea` = "KOR", `United Kingdom of Great Britain and Northern Ireland` = "GBR",
    Egypt = "EGY", Iran = "IRN", Turkey = "TUR", `The former Yugoslav Republic of Macedonia` = "MKD",
    `United Republic of Tanzania` = "TZA", Taiwan = "TWN", `Democratic Republic of the Congo` = "COD",
    Slovakia = "SVK", `Libyan Arab Jamahiriya` = "LBY")
  ai <- match(tolower(d$mapped_country), tolower(names(aliases)))
  d$resolved_iso3[!is.na(ai)] <- unname(aliases[ai[!is.na(ai)]])
  wb <- as.data.frame(rd(file.path(PROJECT, "reference", "worldbank_fy2025.csv")))
  wnames <- c(H = "High income", UM = "Upper middle income", LM = "Lower middle income", L = "Low income")
  d$income_fy2025 <- unname(wnames[wb$wb_FY25_code[match(d$resolved_iso3, wb$wb_code)]])
  d$eligible <- d$initial_eligible & !is.na(d$mapped_country) & !is.na(d$income_fy2025)
  flow <- data.frame(stage = c("Exported respondent records", "Consent recorded", "Initial demographic eligibility criterion met",
    "Included with structured country assigned", "Excluded before consent", "Excluded at initial demographic screen",
    "Structured country unavailable/unmatched"), n = c(nrow(d), sum(d$consented), sum(d$initial_eligible),
    sum(d$eligible), sum(!d$consented), sum(d$consented & !d$initial_eligible), sum(d$initial_eligible &
      !d$eligible)))
  wr(flow, "participant_flow")
  wr(d[c("analysis_id", "consented", "initial_eligible", "eligible", "country_raw", "mapped_country")],
    "cohort_disposition", "data")
  cohort <- d[d$eligible, , drop = FALSE]
  cohort$q8[cohort$q8 == "25-Jan" & !is.na(cohort$q8)] <- "1-25"
  for (v in c("q9_1", "q9_2")) cohort[[v]][cohort[[v]] == "25-Oct" & !is.na(cohort[[v]])] <- "10-25"
  cohort$income_group <- cohort$income_fy2025
  stopifnot(nrow(d) == 3161, sum(d$consented) == 3098, sum(d$initial_eligible) == 2686, nrow(cohort) ==
    2663, length(unique(cohort$mapped_country)) == 101)
  stopifnot(identical(as.integer(table(factor(cohort$income_fy2025, levels = INCOME_LEVELS))), c(1145L,
    911L, 535L, 72L)))
  wr(cohort, "cohort", "data")
  wr(metadata, "metadata", "data")
  inputs <- data.frame(file = c("raw_survey.csv", "country_mapping.csv", "worldbank_fy2025.csv"), sha256 = vapply(c(input,
    file.path(PROJECT, "reference", c("country_mapping.csv", "worldbank_fy2025.csv"))), function(p) digest::digest(file = p,
    algo = "sha256", serialize = FALSE), character(1)))
  wr(inputs, "input_manifest", "validation")
  list(cohort = cohort, metadata = metadata, all = d)
}
