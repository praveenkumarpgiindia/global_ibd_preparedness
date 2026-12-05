# Figures for the final manuscript and supplement. All values are derived in R.

REPORT_INCOME <- c("Low income", "Lower middle income", "Upper middle income", "High income")
REPORT_INCOME_COLOURS <- c(`Low income` = "#C76A24", `Lower middle income` = "#E8AD74", `Upper middle income` = "#72A9C7",
  `High income` = "#154F73")

report_theme <- function(size = 10) {
  ggplot2::theme_minimal(base_size = size, base_family = "sans") + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold",
    size = size + 3), plot.subtitle = ggplot2::element_text(size = size), plot.caption = ggplot2::element_text(size = size -
    2, hjust = 0, colour = "#555555"), panel.grid.major.y = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(),
    strip.text = ggplot2::element_text(face = "bold"), strip.background = ggplot2::element_rect(fill = "#EDF2F5",
      colour = NA), legend.position = "bottom", legend.title = ggplot2::element_blank(), plot.margin = ggplot2::margin(10,
      12, 10, 10))
}

report_palette <- function(categories) {
  colours <- c(`No Access` = "#E0E0E0", `Limited Access` = "#AECEDC", `Moderate Access` = "#4C91B5",
    `Full Access` = "#154F73", `Very uncomfortable` = "#B34E35", Uncomfortable = "#E8AD74", Neutral = "#D5DADF",
    Comfortable = "#72A9C7", `Very comfortable` = "#154F73", `Less than 1 month` = "#154F73", `1-6 months` = "#72A9C7",
    `7-12 months` = "#D5DADF", `1-2 years` = "#E8AD74", `More than 2 years` = "#B34E35", `No impact` = "#E0E0E0",
    `Minimal impact` = "#C9E0EA", `Moderate impact` = "#8DBBD0", `Significant impact` = "#4C91B5",
    `Very significant impact` = "#154F73", Both = "#154F73", `Laparoscopic/minimally invasive surgery` = "#2A8A79",
    `Open surgery` = "#C76A24", Yes = "#154F73", No = "#D5DADF", `Not sure` = "#E8AD74", `Ranked #1` = "#154F73")
  additional <- setdiff(categories, names(colours))
  if (length(additional))
    colours <- c(colours, stats::setNames(grDevices::hcl.colors(length(additional), "Dark 3"), additional))
  colours[categories]
}

save_final_figure <- function(plot, stem, paths, width, height) {
  dir.create(paths$figures, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(paths$figures, paste0(stem, ".png")), plot, width = width, height = height,
    dpi = 300, bg = "white", limitsize = FALSE)
  if (Sys.info()[["sysname"]] == "Darwin") {
    grDevices::quartz(type = "pdf", file = file.path(paths$figures, paste0(stem, ".pdf")), width = width,
      height = height, bg = "white")
    print(plot)
    grDevices::dev.off()
  } else {
    ggplot2::ggsave(file.path(paths$figures, paste0(stem, ".pdf")), plot, width = width, height = height,
      device = grDevices::cairo_pdf, bg = "white", limitsize = FALSE)
  }
  ggplot2::ggsave(file.path(paths$figures, paste0(stem, ".svg")), plot, width = width, height = height,
    device = svglite::svglite, bg = "white", limitsize = FALSE)
}

response_plot <- function(data, title = NULL, show_caption = TRUE, include_unknown = FALSE) {
  if (!include_unknown)
    data <- data[data$category != "Not sure", , drop = FALSE]
  data$group <- factor(data$group, levels = REPORT_INCOME)
  data$category <- factor(data$category, levels = unique(data$category))
  data$panel[is.na(data$panel)] <- ""
  items <- unique(data$item)
  data$item <- factor(data$item, levels = rev(items))
  data$panel <- factor(data$panel, levels = unique(data$panel))
  n_group <- unique(data[c("group", "group_n")])
  label <- stats::setNames(paste0(n_group$group, "\nCohort N=", format(n_group$group_n, big.mark = ",")),
    n_group$group)
  plot <- ggplot2::ggplot(data, ggplot2::aes(x = pct, y = item, fill = category)) + ggplot2::geom_col(width = 0.8,
    colour = "white", linewidth = 0.15, position = ggplot2::position_stack(reverse = TRUE)) + ggplot2::scale_x_continuous(limits = c(0,
    1), breaks = c(0, 0.25, 0.5, 0.75, 1), labels = scales::label_percent(accuracy = 1), expand = ggplot2::expansion(mult = c(0,
    0.01))) + ggplot2::scale_y_discrete(labels = function(x) stringr::str_wrap(x, 38)) + ggplot2::scale_fill_manual(values = report_palette(levels(data$category)),
    drop = FALSE) + ggplot2::facet_grid(rows = ggplot2::vars(panel), cols = ggplot2::vars(group),
    scales = "free_y", space = "free_y", labeller = ggplot2::labeller(group = label)) + ggplot2::labs(title = title,
    x = "Percentage of valid responses", y = NULL, caption = if (show_caption)
      paste("World Bank FY2025. Bars use item-specific valid denominators;", "cohort N is not the denominator for every item. Missing/uncertain responses are excluded.",
        "See accompanying denominator tables.")) + report_theme(9) + ggplot2::theme(axis.text.y = ggplot2::element_text(size = 8),
    legend.text = ggplot2::element_text(size = 8), legend.key.width = grid::unit(1, "cm"))
  plot
}

map_plot <- function(cohort, paths) {
  candidates <- c(file.path(paths$root, "reference", "ne_110m_admin_0_countries.geojson"), file.path(paths$root,
    "inputs", "ne_110m_admin_0_countries.geojson"))
  map_file <- candidates[file.exists(candidates)][1]
  if (is.na(map_file))
    stop("Natural Earth geography reference is missing.")
  country <- cohort |>
    dplyr::count(mapped_country, resolved_iso3, income_fy2025, name = "respondents")
  readr::write_csv(country, file.path(paths$figures, "Figure_1_Geographic_Representation_data.csv"))
  world <- suppressWarnings(sf::st_read(map_file, quiet = TRUE))
  world$join_iso3 <- world[[intersect(c("ADM0_A3", "ISO_A3"), names(world))[1]]]
  world$join_iso3[world$join_iso3 == "KOS"] <- "XKX"
  world <- dplyr::left_join(world, country, by = c(join_iso3 = "resolved_iso3"))
  points <- dplyr::left_join(country, sf::st_drop_geometry(world)[c("join_iso3", "LABEL_X", "LABEL_Y")],
    by = c(resolved_iso3 = "join_iso3"))
  # Approximate map locations for economies absent from the 1:110m polygons.  Existing study map
  # coordinates are retained; Andorra uses 42 30 N, 1 30 E (CIA World Factbook geographical
  # coordinates). These are not respondent locations.
  fallback <- data.frame(resolved_iso3 = c("AND", "BHR", "MLT", "SGP", "HKG"), longitude = c(1.5, 50.55,
    14.38, 103.82, 114.17), latitude = c(42.5, 26.05, 35.94, 1.35, 22.32))
  hit <- match(points$resolved_iso3, fallback$resolved_iso3)
  missing <- is.na(points$LABEL_X)
  points$LABEL_X[missing] <- fallback$longitude[hit[missing]]
  points$LABEL_Y[missing] <- fallback$latitude[hit[missing]]
  stopifnot(nrow(points) == nrow(country), !anyNA(points$LABEL_X), !anyNA(points$LABEL_Y))
  readr::write_csv(points, file.path(paths$figures, "Figure_1_Geographic_Markers_data.csv"))
  ggplot2::ggplot(world) + ggplot2::geom_sf(ggplot2::aes(fill = income_fy2025), colour = "white", linewidth = 0.12) +
    ggplot2::geom_point(data = points, ggplot2::aes(x = LABEL_X, y = LABEL_Y, size = respondents,
      fill = income_fy2025), shape = 21, colour = "#303030", stroke = 0.25, alpha = 0.85) + ggplot2::scale_fill_manual(values = REPORT_INCOME_COLOURS,
    breaks = REPORT_INCOME, na.value = "#E8E8E8", drop = FALSE) + ggplot2::scale_size_continuous(name = "Respondents",
    range = c(1.5, 8), transform = "sqrt", breaks = c(1, 50, 250, 500)) + ggplot2::guides(size = ggplot2::guide_legend(order = 1),
    fill = ggplot2::guide_legend(order = 2)) + ggplot2::coord_sf(xlim = c(-180,
    180), ylim = c(-60, 90), expand = FALSE) + ggplot2::labs(title = "Figure 1. Geographic representation",
    fill = NULL, subtitle = paste0(format(nrow(cohort), big.mark = ","), " respondents across ",
      nrow(country), " countries/economies"), caption = "Markers show approximate country/economy locations and increase in size with respondent count; they are not individual respondent locations. Grey polygons: no included respondents.") +
    ggplot2::theme_void(base_family = "sans", base_size = 11) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold",
    size = 17), plot.subtitle = ggplot2::element_text(size = 11), legend.position = "bottom", plot.caption = ggplot2::element_text(hjust = 0,
    size = 9), plot.margin = ggplot2::margin(12, 12, 12, 12))
}

score_distribution_plot <- function(scores) {
  scores <- scores[!is.na(scores$main_score), ]
  scores$income_fy2025 <- factor(scores$income_fy2025, REPORT_INCOME)
  counts <- scores |>
    dplyr::count(income_fy2025, name = "n")
  labs <- stats::setNames(paste0(counts$income_fy2025, "\nn=", counts$n), counts$income_fy2025)
  a <- ggplot2::ggplot(scores, ggplot2::aes(x = income_fy2025, y = main_score, fill = income_fy2025)) +
    ggplot2::geom_boxplot(width = 0.6, outlier.shape = NA, linewidth = 0.4) + ggplot2::scale_fill_manual(values = REPORT_INCOME_COLOURS,
    guide = "none") + ggplot2::scale_x_discrete(labels = labs) + ggplot2::scale_y_continuous(limits = c(0,
    2), breaks = seq(0, 2, 0.5)) + ggplot2::labs(title = "A. Score distribution", x = NULL, y = "Preparedness score (0–2)") +
    report_theme()
  b <- ggplot2::ggplot(scores, ggplot2::aes(x = main_score, colour = income_fy2025)) + ggplot2::stat_ecdf(linewidth = 0.9) +
    ggplot2::scale_colour_manual(values = REPORT_INCOME_COLOURS) + ggplot2::scale_x_continuous(limits = c(0,
    2), breaks = seq(0, 2, 0.5)) + ggplot2::scale_y_continuous(labels = scales::label_percent()) +
    ggplot2::labs(title = "B. Empirical cumulative distribution", x = "Preparedness score (0–2)",
      y = "Cumulative proportion") + report_theme()
  a/b + patchwork::plot_annotation(title = "Supplementary Figure 5. Continuous preparedness score",
    caption = "Item-weighted mean of available values from 81 specified items. Boxes: median and interquartile range; whiskers: 1.5 times the interquartile range. Outliers omitted from boxes; all valid scores enter the ECDF.")
}

score_sensitivity_plot <- function(scores) {
  vars <- c(main_score = "Main: item-weighted", equal_domain_score = "A: equal-domain", seven_domain_score = "B: equal-domain, ≥7 domains",
    half_items_score = "C: item-weighted, ≥41 items")
  z <- scores |>
    tidyr::pivot_longer(tidyselect::all_of(names(vars)), names_to = "analysis", values_to = "score") |>
    dplyr::filter(!is.na(score))
  z$analysis <- factor(vars[z$analysis], levels = vars)
  z$income_fy2025 <- factor(z$income_fy2025, REPORT_INCOME)
  ns <- z |>
    dplyr::count(analysis, income_fy2025, name = "n")
  ggplot2::ggplot(z, ggplot2::aes(x = income_fy2025, y = score, fill = income_fy2025)) + ggplot2::geom_boxplot(width = 0.6,
    outlier.shape = NA, linewidth = 0.4) + ggplot2::geom_text(data = ns, ggplot2::aes(y = 2.08, label = paste0("n=",
    n)), size = 3, inherit.aes = TRUE) + ggplot2::facet_wrap(ggplot2::vars(analysis), ncol = 2) +
    ggplot2::scale_fill_manual(values = REPORT_INCOME_COLOURS, guide = "none") + ggplot2::scale_x_discrete(labels = c(`Low income` = "LIC",
    `Lower middle income` = "LMIC", `Upper middle income` = "UMIC", `High income` = "HIC")) + ggplot2::scale_y_continuous(limits = c(0,
    2.2), breaks = seq(0, 2, 0.5)) + ggplot2::labs(title = "Supplementary Figure 6. Preparedness-score sensitivity analyses",
    x = NULL, y = "Preparedness score (0–2)", caption = "All analyses use the same response coding. Domain means require at least one valid item. The half-item analysis requires 41 of 81 items overall.") +
    report_theme(10)
}

render_final_figures <- function(root = getwd()) {
  stopifnot(requireNamespace("patchwork", quietly = TRUE), requireNamespace("svglite", quietly = TRUE))
  paths <- report_paths(root)
  dir.create(paths$figures, recursive = TRUE, showWarnings = FALSE)
  cohort <- read_report_csv(file.path(paths$data, "cohort.csv"))
  descriptive <- read_report_csv(file.path(paths$data, "descriptive_cohort.csv"))
  metadata <- read_report_csv(file.path(paths$data, "metadata.csv"))
  scores <- read_report_csv(file.path(paths$data, "scores.csv"))
  labels <- question_label_lookup(metadata)
  data <- build_figure_data(descriptive, scores, labels)
  names(data)[names(data) == "Figure_6_Continuous_Preparedness"] <- "Supplementary_Figure_5_Preparedness_Summary"
  obsolete_summary <- file.path(paths$figures, "Figure_6_Continuous_Preparedness_data.csv")
  if (file.exists(obsolete_summary))
    unlink(obsolete_summary)
  for (nm in names(data)) if ("panel" %in% names(data[[nm]])) {
    data[[nm]]$panel <- sub("Drivers of inequitable IBD care", "Perceived contributors to inequitable IBD care",
      data[[nm]]$panel, fixed = TRUE)
  }
  for (nm in names(data)) readr::write_csv(data[[nm]], file.path(paths$figures, paste0(nm, "_data.csv")))
  plots <- list()
  plots$Figure_1_Geographic_Representation <- map_plot(cohort, paths)
  save_final_figure(plots[[1]], names(plots)[1], paths, 14, 7)
  panels <- list()
  specs <- list(c("Figure_2a_Multidisciplinary_Access", "A. Multidisciplinary care access"), c("Figure_2b_Diagnostic_Access",
    "B. Access to diagnostic investigations"), c("Figure_3a_Diagnostic_Delays", "A. Delays across the care pathway"),
    c("Figure_3b_Misdiagnosis", "B. Diagnostic confusion before IBD diagnosis"), c("Figure_4_Therapy_Access",
      "Figure 4. Therapeutic access"), c("Figure_5_Surgical_Capacity", "Figure 5. Surgical capacity"),
    c("Supplementary_Figure_1_Comfort_Difficult_IBD", "Supplementary Figure 1. Clinical comfort"),
    c("Supplementary_Figure_2_Education_Training", "Supplementary Figure 2. Education and training"),
    c("Supplementary_Figure_3_Research_Participation_and_Gaps", "Supplementary Figure 3. Research participation and priorities"),
    c("Supplementary_Figure_4_Policy_Sociocultural", "Supplementary Figure 4. Sociocultural barriers and perceived contributors to inequity"))
  for (s in specs) {
    z <- data[[s[1]]]
    p <- response_plot(z, s[2])
    h <- max(5.5, 2.4 + 0.42 * length(unique(paste(z$panel, z$item))))
    save_final_figure(p, s[1], paths, 15, h)
    panels[[s[1]]] <- p
  }
  plots$Figure_2_Multidisciplinary_and_Diagnostic_Access <- (panels$Figure_2a_Multidisciplinary_Access +
    ggplot2::labs(caption = NULL))/(panels$Figure_2b_Diagnostic_Access + ggplot2::labs(caption = NULL)) +
    patchwork::plot_annotation(title = "Figure 2. Multidisciplinary support and diagnostic access",
      caption = "World Bank FY2025. Item-specific valid response denominators are reported in the accompanying tables; cohort N is shown above each income group.")
  save_final_figure(plots$Figure_2_Multidisciplinary_and_Diagnostic_Access, "Figure_2_Multidisciplinary_and_Diagnostic_Access",
    paths, 15, 12)
  plots$Figure_3_Delays_and_Diagnostic_Confusion <- ((panels$Figure_3a_Diagnostic_Delays + ggplot2::labs(caption = NULL))/(panels$Figure_3b_Misdiagnosis +
    ggplot2::labs(caption = NULL))) + patchwork::plot_layout(heights = c(1, 2.4)) + patchwork::plot_annotation(title = "Figure 3. Care delays and diagnostic confusion",
    caption = "Delay proportions exclude Not sure responses. Diagnostic confusion bars show the percentage ranking the condition first among valid responses for that item.")
  save_final_figure(plots$Figure_3_Delays_and_Diagnostic_Confusion, "Figure_3_Delays_and_Diagnostic_Confusion",
    paths, 15, 14)
  plots$Supplementary_Figure_5_Preparedness_Distribution <- score_distribution_plot(scores)
  save_final_figure(plots$Supplementary_Figure_5_Preparedness_Distribution, "Supplementary_Figure_5_Preparedness_Distribution",
    paths, 12, 10)
  plots$Supplementary_Figure_6_Score_Sensitivity <- score_sensitivity_plot(scores)
  save_final_figure(plots$Supplementary_Figure_6_Score_Sensitivity, "Supplementary_Figure_6_Score_Sensitivity",
    paths, 12, 8)
  gi <- descriptive[descriptive$q4 %in% c("General Gastroenterologist", "IBD physician (has received training specific to IBD)"),
    ]
  gi_data <- categorical_summary(gi, paste0("q10_", 1:5), "income_fy2025", labels, transform = function(x) map_ordered_label(x,
    IBD_COMFORT_LEVELS), levels = IBD_COMFORT_LEVELS)
  readr::write_csv(gi_data, file.path(paths$figures, "Supplementary_Figure_7_GI_IBD_Clinical_Comfort_data.csv"))
  plots$Supplementary_Figure_7_GI_IBD_Clinical_Comfort <- response_plot(gi_data, "Supplementary Figure 7. Clinical comfort among GI/IBD physicians")
  save_final_figure(plots$Supplementary_Figure_7_GI_IBD_Clinical_Comfort, "Supplementary_Figure_7_GI_IBD_Clinical_Comfort",
    paths, 15, 6.5)
  policy_summary <- build_policy_response_summary(paths)
  policy_summary <- policy_summary[policy_summary$income != "Overall", , drop = FALSE]
  categories <- c(Yes = "yes_n", No = "no_n", `Not sure` = "not_sure_n")
  policy <- dplyr::bind_rows(lapply(names(categories), function(category_name) {
    policy_summary |>
      dplyr::transmute(classification = "income_fy2025", group = income, variable, item,
        category = category_name, n = .data[[categories[[category_name]]]],
        denominator = answered_n, group_n = cohort_n, missing_n = blank_n,
        invalid_n = 0L, pct = n / denominator, panel = "", known_denominator = known_n)
  }))
  readr::write_csv(policy, file.path(paths$figures, "Supplementary_Figure_8_Policy_Availability_data.csv"))
  data$Supplementary_Figure_8_Policy_Availability <- policy
  plots$Supplementary_Figure_8_Policy_Availability <- response_plot(policy,
    "Supplementary Figure 8. Policy and programme availability", show_caption = FALSE, include_unknown = TRUE) +
    ggplot2::labs(x = "Percentage of all answered responses (Yes + No + Not sure)",
      caption = paste("Only blank responses are excluded; header cohort N is not the bar denominator. Not sure remains unscored.\n",
        "Table S12 gives Yes/No/Not sure counts, answered and known denominators, blanks and conditional Yes/No percentages.")) +
    ggplot2::theme(panel.spacing.x = grid::unit(0.7, "cm"))
  save_final_figure(plots$Supplementary_Figure_8_Policy_Availability, "Supplementary_Figure_8_Policy_Availability",
    paths, 15, 9)
  denom <- dplyr::bind_rows(lapply(names(data), function(nm) {
    z <- data[[nm]]
    if (!all(c("denominator", "group_n", "variable") %in% names(z)))
      return(NULL)
    z |>
      dplyr::select(variable, item, group, group_n, denominator, missing_n, invalid_n) |>
      dplyr::distinct() |>
      dplyr::mutate(figure = nm, .before = 1)
  }))
  readr::write_csv(denom, file.path(paths$tables, "figure_item_denominators.csv"))
  invisible(c(plots, panels))
}
