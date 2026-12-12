prepared <- readRDS(prepared_data_file)
span <- stable_span(prepared$channel_year)
stories <- definition_outcomes(prepared$segments, read_llm_sample_notnews()) |>
  dplyr::mutate(
    both = political_relevance * societal_focus,
    public_only = political_relevance * (1 - societal_focus),
    context_only = (1 - political_relevance) * societal_focus,
    neither = (1 - political_relevance) * (1 - societal_focus)
  )
design <- subset(news_design(stories, "airtime"), coded & year %in% span)
categories <- tibble::tibble(
  outcome = c("both", "public_only", "context_only", "neither"),
  subject = rep(c("Public affairs", "Other subjects"), each = 2),
  explains = rep(c("Yes", "No"), 2)
)
annual <- purrr::map(categories$outcome, \(o) share_by(design, o, "year", "w_airtime")) |>
  purrr::list_rbind() |>
  dplyr::mutate(year = as.integer(group)) |>
  dplyr::left_join(categories, by = "outcome")
totals <- dplyr::summarise(annual, share = sum(estimate), categories = dplyr::n(), .by = year)
stopifnot(all(totals$categories == 4), all(abs(totals$share - 1) < 1e-10))

# Each year has equal weight in the trend. Its sampling variance comes from the stratified story sample.
slope_weights <- function(year, weight = rep(1, length(year))) {
  centered <- year - stats::weighted.mean(year, weight)
  weight * centered / sum(weight * centered^2)
}
rates <- annual |>
  dplyr::summarise(
    rate = 10 * sum(slope_weights(year) * estimate),
    rate_se = 10 * sqrt(sum((slope_weights(year) * se)^2)), .by = c(outcome, subject, explains)
  )
rates |>
  dplyr::transmute(subject, explains, rate_label = signed(rate), lo = signed(rate - 1.96 * rate_se),
                   hi = signed(rate + 1.96 * rate_se)) |>
  write_data_table(file.path(table_dir, "joint_trends.tex"),
                   c("Subject", "Explains social context?", "Change", "Lower", "Upper"), "llrrr")

plot_data <- annual |>
  dplyr::mutate(
    subject = factor(subject, levels = c("Public affairs", "Other subjects")),
    treatment = factor(explains, levels = c("Yes", "No"),
                       labels = c("Explains social context", "No social context recorded"))
  )
joint_plot <- ggplot2::ggplot(plot_data, ggplot2::aes(year, estimate)) +
  ggplot2::geom_line(colour = "grey65", linewidth = 0.4) +
  ggplot2::geom_point(colour = "#08519C", size = 1.1) +
  ggplot2::facet_grid(treatment ~ subject) +
  ggplot2::scale_x_continuous(breaks = year_breaks) +
  ggplot2::scale_y_continuous(limits = c(0, 1), labels = scales::label_percent(accuracy = 1)) +
  ggplot2::labs(x = NULL, y = "Share of all coded story airtime") +
  theme_paper()
save_evidence(joint_plot, "joint_coverage")

# Allow every unclassified story to take either label; the denominator now includes its airtime.
bounds <- stories |>
  dplyr::filter(domain, year %in% span) |>
  dplyr::summarise(
    coded_share = stats::weighted.mean(political_relevance[coded], w_airtime[coded]),
    low = sum(w_airtime[coded] * political_relevance[coded]) / sum(w_airtime),
    high = low + sum(w_airtime[!coded]) / sum(w_airtime), .by = year
  ) |>
  dplyr::arrange(year)
bound_slope <- function(weights) {
  c(
    lower = sum(weights * ifelse(weights > 0, bounds$low, bounds$high)),
    upper = sum(weights * ifelse(weights > 0, bounds$high, bounds$low))
  )
}
overall <- 10 * bound_slope(slope_weights(bounds$year))
local_upper <- vapply(bounds$year, \(focal) {
  weights <- exp(-0.5 * ((bounds$year - focal) / 9)^2)
  weights[weights <= 1e-10] <- 0 # Match the Gaussian weight cutoff in incline's local polynomial.
  bound_slope(slope_weights(bounds$year, weights))[["upper"]]
}, numeric(1))

caption_shares <- readRDS(captions_file)$notnews |>
  dplyr::filter(outcome %in% c("nonpolitical", "nosocietal"), year %in% caption_overlap_years) |>
  dplyr::transmute(
    year, definition = dplyr::recode(outcome, nonpolitical = "d2_nonpolitical", nosocietal = "d4_nosocietal"),
    caption = 1 - estimate, caption_se = se
  )
comparison <- readr::read_csv(file.path(derived_dir, "annual_airtime.csv"), show_col_types = FALSE) |>
  dplyr::inner_join(caption_shares, by = c("year", "definition"), relationship = "one-to-one")
stopifnot(nrow(comparison) == 2 * length(caption_overlap_years))
comparison |>
  dplyr::summarise(
    abstract = mean(share), abstract_se = sqrt(sum(se^2)) / dplyr::n(),
    caption = mean(caption), caption_se = sqrt(sum(caption_se^2)) / dplyr::n(),
    .by = c(definition, panel)
  ) |>
  dplyr::transmute(
    measure = panel, abstracts = paste0(fmt_share(abstract), " (", fmt_share(abstract_se), ")"),
    captions = paste0(fmt_share(caption), " (", fmt_share(caption_se), ")"), gap = signed(caption - abstract)
  ) |>
  write_data_table(file.path(table_dir, "sources_overlap.tex"), c("Measure", "Abstracts", "Captions", "Gap"), "lrrr")
write_macros(c(
  publicCodedRate = signed(10 * sum(slope_weights(bounds$year) * bounds$coded_share)),
  publicOnlyDecline = fmt_share(-rates$rate[rates$outcome == "public_only"]),
  missingLower = signed(overall[["lower"]]), missingUpper = signed(overall[["upper"]]),
  missingLocalUpper = signed(max(local_upper))
), file.path(table_dir, "macros_joint.tex"))
