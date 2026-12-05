# CR2 for an unadjusted model of independent income-group means, identity working covariance.
# Countries are nested within income groups. The closed-form calculation below is algebraically
# equivalent to Bell-McCaffrey CR2 and is checked against clubSandwich.
group_component <- function(y, country) {
  ok <- is.finite(y) & !is.na(country)
  y <- y[ok]
  country <- country[ok]
  ids <- sort(unique(country))
  n <- length(y)
  ng <- as.numeric(table(factor(country, levels = ids)))
  ans <- list(mean = if (n) mean(y) else NA_real_, n = n, g = length(ids), v = NA_real_, tr = NA_real_,
    ss = NA_real_)
  if (length(ids) < 2)
    return(ans)
  r <- as.numeric(tapply(y - mean(y), factor(country, levels = ids), sum))
  a <- 1/sqrt(1 - ng/n)
  K <- (diag(ng) - outer(ng, ng)/n) * outer(a, a)/n^2
  ans$v <- sum((r * a/n)^2)
  ans$tr <- sum(diag(K))
  ans$ss <- sum(K * K)
  ans
}
contrast_components <- function(a, b) {
  est <- a$mean - b$mean
  se <- sqrt(a$v + b$v)
  df <- (a$tr + b$tr)^2/(a$ss + b$ss)
  if (!is.finite(se) || !is.finite(df) || se <= 0)
    return(c(estimate = est, se = se, df = df, ci_low = NA, ci_high = NA, p = NA))
  c(estimate = est, se = se, df = df, ci_low = est - qt(0.975, df) * se, ci_high = est + qt(0.975,
    df) * se, p = 2 * pt(abs(est/se), df, lower.tail = FALSE))
}
official_omnibus <- function(y, income, country, label, cohort) {
  dat <- data.frame(y = y, income = factor(income, levels = INCOME_LEVELS), country = country)
  dat <- dat[complete.cases(dat), ]
  out <- data.frame(cohort = cohort, variable = label, n = nrow(dat), countries = length(unique(dat$country)),
    F_stat = NA_real_, df_num = NA_real_, df_denom = NA_real_, p = NA_real_, method = "CR2 approximate Hotelling T-squared (HTZ)",
    status = "not_estimable")
  if (!requireNamespace("clubSandwich", quietly = TRUE)) {
    out$status <- "clubSandwich_not_installed"
    return(out)
  }
  if (length(unique(dat$income)) < 4) {
    out$status <- "fewer_than_four_income_groups"
    return(out)
  }
  if (any(tapply(dat$country, dat$income, function(x) length(unique(x))) < 2)) {
    out$status <- "income_group_has_fewer_than_two_countries"
    return(out)
  }
  tryCatch({
    fit <- lm(y ~ income, data = dat)
    V <- clubSandwich::vcovCR(fit, cluster = dat$country, type = "CR2")
    w <- clubSandwich::Wald_test(fit, constraints = clubSandwich::constrain_zero(2:4), vcov = V,
      test = "HTZ")
    out$F_stat <- w$Fstat
    out$df_num <- w$df_num
    out$df_denom <- w$df_denom
    out$p <- w$p_val
    out$status <- if (is.finite(out$p))
      "estimated_exploratory" else "nonfinite_test"
    out
  }, error = function(e) {
    out$status <- conditionMessage(e)
    out
  })
}
run_inference <- function(d, z, ep) {
  output <- list()
  support <- list()
  omnibus <- list()
  verify <- list()
  sets <- list(full_cohort = rep(TRUE, nrow(d)), GI_IBD_physicians = d$q4 %in% GI_PROFESSIONS)
  scenarios <- c("main_score", "equal_domain_score", "seven_domain_score", "half_items_score")
  for (co in names(sets)) {
    ids <- d$analysis_id[sets[[co]]]
    variables <- unique(ep$variable)
    for (v in variables) {
      e <- ep[ep$variable == v & ep$analysis_id %in% ids, ]
      y <- e$outcome
      parts <- setNames(lapply(INCOME_LEVELS, function(g) {
        ii <- which(e$income_fy2025 == g)
        group_component(y[ii], e$mapped_country[ii])
      }), INCOME_LEVELS)
      for (g in INCOME_LEVELS) {
        a <- parts[[g]]
        support[[length(support) + 1]] <- data.frame(cohort = co, variable = v, item = e$item[1],
          family = e$family[1], income = g, n = a$n, countries = a$g, yes = round(a$n * a$mean),
          pct = 100 * a$mean)
      }
      # Policy items are descriptive only; do not introduce additional hypothesis tests.
      if (e$family[1] == "q37")
        next
      for (g in INCOME_LEVELS[-1]) {
        a <- parts[[g]]
        b <- parts[[1]]
        cc <- contrast_components(a, b)
        output[[length(output) + 1]] <- cbind(data.frame(cohort = co, variable = v, item = e$item[1],
          family = e$family[1], primary_domain = e$primary_domain[1], contrast = paste(g, "vs High income"),
          income = g, n_group = a$n, n_reference = b$n, countries_group = a$g, countries_reference = b$g,
          pct_group = 100 * a$mean, pct_reference = 100 * b$mean, status = if (a$g < 2 || b$g <
          2)
          "not_estimable_fewer_than_two_countries" else if (!is.finite(cc["p"]))
          "zero_variance_or_nonfinite" else if (cc["df"] < 4)
          "very_low_effective_df" else "estimable_exploratory"), as.data.frame(as.list(cc)))
      }
      if (co == "full_cohort")
        omnibus[[length(omnibus) + 1]] <- cbind(family = e$family[1], official_omnibus(y, e$income_fy2025,
          e$mapped_country, v, co))
    }
  }
  br <- dplyr::bind_rows(output)
  for (v in c("estimate", "se", "ci_low", "ci_high")) br[[v]] <- 100 * br[[v]]
  br$p_fdr_within_family <- ave(br$p, interaction(br$cohort, br$family), FUN = bh)
  wr(br, "binary_CR2_contrasts")
  wr(dplyr::bind_rows(support), "binary_country_support")
  oo <- dplyr::bind_rows(omnibus)
  oo$p_fdr_within_family <- ave(oo$p, oo$family, FUN = bh)
  wr(oo, "binary_CR2_omnibus")
  sr <- list()
  so <- list()
  gs <- list()
  for (co in names(sets)) for (sc in scenarios) {
    ii <- which(sets[[co]])
    dd <- d[ii, ]
    y <- z$scores[[sc]][ii]
    parts <- setNames(lapply(INCOME_LEVELS, function(g) {
      jj <- which(dd$income_fy2025 == g)
      group_component(y[jj], dd$mapped_country[jj])
    }), INCOME_LEVELS)
    for (g in INCOME_LEVELS) {
      jj <- which(dd$income_fy2025 == g)
      gs[[length(gs) + 1]] <- cbind(cohort = co, scenario = sc, income = g, countries = parts[[g]]$g,
        as.data.frame(as.list(safe_summary(y[jj]))))
    }
    for (g in INCOME_LEVELS[-1]) {
      a <- parts[[g]]
      b <- parts[[1]]
      cc <- contrast_components(a, b)
      sr[[length(sr) + 1]] <- cbind(data.frame(cohort = co, scenario = sc, income = g, contrast = paste(g,
        "vs High income"), n_group = a$n, n_reference = b$n, countries_group = a$g, countries_reference = b$g,
        mean_group = a$mean, mean_reference = b$mean, status = if (a$g < 2 || b$g < 2)
          "not_estimable_fewer_than_two_countries" else if (!is.finite(cc["p"]))
          "zero_variance_or_nonfinite" else if (cc["df"] < 4)
          "very_low_effective_df" else "estimable_exploratory"), as.data.frame(as.list(cc)))
    }
    so[[length(so) + 1]] <- official_omnibus(y, dd$income_fy2025, dd$mapped_country, sc, co)
  }
  sr <- dplyr::bind_rows(sr)
  sr$p_fdr_within_specification <- ave(sr$p, interaction(sr$cohort, sr$scenario), FUN = bh)
  wr(sr, "score_CR2_contrasts")
  wr(dplyr::bind_rows(gs), "score_summary_by_cohort_income")
  wr(dplyr::bind_rows(so), "score_CR2_omnibus")
  # Representative coefficient-specific checks against the official implementation.
  if (requireNamespace("clubSandwich", quietly = TRUE))
    for (co in names(sets)) for (v in c("main_score", "q10_1__comfortable", "q11__selection_7", "q11__selection_10")) {
      if (v == "main_score") {
        ii <- which(sets[[co]])
        dd <- data.frame(y = z$scores$main_score[ii], income = d$income_fy2025[ii], country = d$mapped_country[ii])
        rr <- sr[sr$cohort == co & sr$scenario == v, ]
        scale <- 1
      } else {
        e <- ep[ep$variable == v & ep$analysis_id %in% d$analysis_id[sets[[co]]], ]
        dd <- data.frame(y = e$outcome, income = e$income_fy2025, country = e$mapped_country)
        rr <- br[br$cohort == co & br$variable == v, ]
        scale <- 100
      }
      dd <- dd[complete.cases(dd), ]
      dd$income <- factor(dd$income, levels = INCOME_LEVELS)
      fit <- lm(y ~ income, data = dd)
      ct <- clubSandwich::coef_test(fit, vcov = "CR2", cluster = dd$country, test = "Satterthwaite")
      for (j in 2:4) {
        a <- rr[rr$income == INCOME_LEVELS[j], ]
        dif <- max(abs(c(ct$beta[j] * scale - a$estimate, ct$SE[j] * scale - a$se, ct$df_Satt[j] -
          a$df, ct$p_Satt[j] - a$p)), na.rm = TRUE)
        verify[[length(verify) + 1]] <- data.frame(cohort = co, variable = v, income = INCOME_LEVELS[j],
          max_absolute_difference = dif, pass = dif < 1e-07)
      }
    }
  vv <- dplyr::bind_rows(verify)
  wr(vv, "CR2_clubSandwich_validation", "validation")
  if (nrow(vv))
    stopifnot(all(vv$pass))
  list(binary = br, scores = sr)
}

demographic_tests <- function(d, scores) {
  rows <- list()
  for (tbl in c("Table1", "Median_split")) {
    dd <- d
    g <- dd$income_fy2025
    if (tbl == "Median_split") {
      ok <- !is.na(scores$median_group)
      dd <- dd[ok, ]
      g <- scores$median_group[ok]
    }
    age <- suppressWarnings(as.numeric(dd$q1))
    wt <- tryCatch(oneway.test(age ~ factor(g)), error = function(e) NULL)
    rows[[length(rows) + 1]] <- data.frame(table = tbl, variable = "q1", category = "Age", method = "Welch one-way test; descriptive, not country-cluster adjusted",
      p = if (is.null(wt))
        NA else wt$p.value)
    for (v in c("q2", "q4", "q5", "q6", "q7", "q8", "q9_1", "q9_2")) {
      if (v %in% IBD_MULTISELECT) {
        choices <- split_multiselect(dd[[v]])
        opts <- sort(unique(unlist(choices)))
        xs <- setNames(lapply(opts, function(op) {
          y <- vapply(choices, function(x) op %in% x, logical(1))
          y[lengths(choices) == 0] <- NA
          y
        }), opts)
      } else xs <- list(All = dd[[v]])
      for (cat in names(xs)) {
        tab <- table(xs[[cat]], g)
        tt <- tryCatch(suppressWarnings(chisq.test(tab, correct = FALSE)), error = function(e) NULL)
        rows[[length(rows) + 1]] <- data.frame(table = tbl, variable = v, category = cat, method = "Pearson chi-square; descriptive, not country-cluster adjusted",
          p = if (is.null(tt))
          NA else tt$p.value)
      }
    }
  }
  x <- dplyr::bind_rows(rows)
  x$p_fdr_within_table <- ave(x$p, x$table, FUN = bh)
  wr(x, "demographic_descriptive_tests")
}
