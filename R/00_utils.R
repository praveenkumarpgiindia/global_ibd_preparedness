`%||%` <- function(x, y) if (is.null(x) || !length(x) || all(is.na(x))) y else x
income_levels <- c("Low income", "Lower middle income", "Upper middle income", "High income")
INCOME_LEVELS <- rev(income_levels)
GI_PROFESSIONS <- c("General Gastroenterologist", "IBD physician (has received training specific to IBD)")
required_packages <- function(p) {
  z <- p[!vapply(p, requireNamespace, logical(1), quietly = TRUE)]
  if (length(z))
    stop("Install required packages: ", paste(z, collapse = ", "))
}
required_packages(c("readr", "dplyr", "tidyr", "stringr", "stringi", "tibble", "digest", "jsonlite",
  "clubSandwich"))
clean_text <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  stringr::str_squish(x)
}
normalize_country <- function(x) stringr::str_squish(gsub("[^a-z ]", "", tolower(stringi::stri_trans_general(trimws(x),
  "Latin-ASCII"))))
row_mean_or_na <- function(x) {
  x <- as.matrix(x)
  z <- rowMeans(x, na.rm = TRUE)
  z[rowSums(!is.na(x)) == 0] <- NA_real_
  z
}
wr <- function(x, name, where = "tables") {
  readr::write_csv(x, file.path(PROJECT, "outputs", where, paste0(name, ".csv")), na = "")
}
rd <- function(path) readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE, progress = FALSE)
safe_summary <- function(y) {
  y <- y[is.finite(y)]
  if (!length(y))
    return(c(n = 0, mean = NA, sd = NA, median = NA, q1 = NA, q3 = NA, min = NA, max = NA))
  c(n = length(y), mean = mean(y), sd = sd(y), median = median(y), q1 = unname(quantile(y, 0.25)),
    q3 = unname(quantile(y, 0.75)), min = min(y), max = max(y))
}
bh <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)
  out[ok] <- p.adjust(x[ok], "BH")
  out
}
