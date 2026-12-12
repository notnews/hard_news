prepared <- readRDS(prepared_data_file)
span <- stable_span(prepared$channel_year)
anchors <- c(min(span), interior_anchors, max(span))

codes <- read_llm_sample_notnews()
codes_full <- read_strict_csv(raw_path("llm_sample_codes_notnews.csv")) |>
  dplyr::select(sample_id, political_relevance_justification, societal_focus_justification)
outcomes <- definition_outcomes(prepared$segments, codes)
fits <- definition_curves(outcomes |> dplyr::filter(domain), span, anchors)
definitions <- list(
  status = outcomes |>
    dplyr::filter(domain, year %in% span) |>
    dplyr::count(notnews_status, name = "n"),
  crosstab = definition_crosstab(outcomes, span),
  curves = tidyr::unnest(dplyr::select(fits, -anchors), curve),
  anchors = tidyr::unnest(dplyr::select(fits, -curve), anchors),
  disagreements = definition_disagreements(outcomes, codes_full, span)
)
saveRDS(definitions, definitions_file)

# Figure: the soft-type curves overlaid, and notnews's discordant and uncoded shares.
curves <- definitions$curves
soft_like <- curves |>
  dplyr::filter(
    definition %in% c("d1_soft", "d1_posterior", "d1_posterior_coded", "d2_nonpolitical", "d3_soft", "d4_nosocietal")
  ) |>
  dplyr::mutate(definition = factor(definition_labels[definition], levels = definition_labels))
status_like <- curves |>
  dplyr::filter(definition %in% c("d3_discordant", "d3_uncoded")) |>
  dplyr::mutate(definition = factor(definition_labels[definition], levels = definition_labels))
plot_panel <- function(data, y_label) {
  ggplot2::ggplot(data, ggplot2::aes(year, fitted, colour = definition, fill = definition)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), alpha = 0.12, colour = NA) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::scale_colour_manual(values = definition_colours, name = NULL) +
    ggplot2::scale_fill_manual(values = definition_colours, name = NULL) +
    ggplot2::scale_x_continuous(breaks = year_breaks) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2)) +
    ggplot2::labs(x = NULL, y = y_label) +
    theme_paper()
}
save_evidence(plot_panel(soft_like, "Share of airtime"), "definitions")
axis_labels <- c(
  d2_nonpolitical = "Concerns public affairs",
  d4_nosocietal = "Explains broader social conditions or consequences"
)
design <- subset(news_design(outcomes, "airtime"), coded & year %in% span)
annual <- purrr::map(names(axis_labels), \(measure) share_by(design, measure, "year", "w_airtime")) |>
  purrr::list_rbind() |>
  dplyr::transmute(
    year = as.integer(group), definition = outcome, share = 1 - estimate, se, panel = axis_labels[outcome]
  )
readr::write_csv(annual, file.path(derived_dir, "annual_airtime.csv"))
positive <- curves |>
  dplyr::filter(definition %in% names(axis_labels)) |>
  dplyr::transmute(year, panel = axis_labels[definition], share = 1 - fitted, lo = 1 - upper, hi = 1 - lower)
plot_axes <- ggplot2::ggplot(positive, ggplot2::aes(year, share)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = "#C9DCEC") +
  ggplot2::geom_point(data = annual, colour = "grey35", size = 1.3) +
  ggplot2::geom_line(colour = "#08519C", linewidth = 0.8) +
  ggplot2::facet_wrap(~panel, ncol = 1) +
  ggplot2::scale_x_continuous(breaks = year_breaks) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1), limits = c(0, 1)) +
  ggplot2::labs(x = NULL, y = "Share of coded story airtime") +
  theme_paper()
save_evidence(plot_axes, "definitions_main")
save_evidence(plot_panel(status_like, "Share of airtime"), "definitions_status")

# Numbers quoted in the text, in their own macro file because stage 04 writes macros.tex.
anchors_table <- definitions$anchors
pick <- function(d, q, what = "estimate") {
  anchors_table |>
    dplyr::filter(definition == d, quantity == as.character(q)) |>
    dplyr::pull(what)
}
status <- definitions$status
crosstab <- definitions$crosstab |> dplyr::filter(table == "scheme2020_by_notnews")
share_of <- function(s, n) {
  rows <- crosstab$scheme2020 == s
  sum(crosstab$airtime_share[rows & crosstab$notnews == n]) / sum(crosstab$airtime_share[rows])
}
public <- dplyr::filter(annual, definition == "d2_nonpolitical")
interior <- dplyr::filter(public, year > min(year), year < max(year))
write_macros(c(
  publicEighty = round(100 * (1 - pick("d2_nonpolitical", 1980))),
  publicNinety = round(100 * (1 - pick("d2_nonpolitical", 1990))),
  publicTwoThousand = round(100 * (1 - pick("d2_nonpolitical", 2000))),
  publicTen = round(100 * (1 - pick("d2_nonpolitical", 2010))),
  publicRank = fmt_statistic(stats::cor(public$year, public$share, method = "spearman")),
  publicRankInterior = fmt_statistic(stats::cor(interior$year, interior$share, method = "spearman")),
  altUncodedYA = fmt_share(pick("d3_uncoded", min(span))), altUncodedYF = fmt_share(pick("d3_uncoded", max(span))),
  altPaperCodedYA = fmt_share(pick("d1_posterior_coded", min(span))),
  altPaperCodedYF = fmt_share(pick("d1_posterior_coded", max(span))),
  altPaperCodedChange = fmt_share(pick("d1_posterior_coded", "change")),
  altTopicHardNeither = fmt_share(share_of("hard", "soft")),
  altTopicHardOneAxis = fmt_share(share_of("hard", "discordant")),
  altTopicSoftNeither = fmt_share(share_of("soft", "soft")),
  nAltTotal = prettyNum(sum(status$n), big.mark = ","),
  nAltCoded = prettyNum(sum(status$n[status$notnews_status %in% c("classified", "discordant")]), big.mark = ","),
  nAltUncoded = prettyNum(sum(status$n[!status$notnews_status %in% c("classified", "discordant")]), big.mark = ",")
), file.path(table_dir, "macros_definitions.tex"))

# Table of anchors by definition.
definitions$anchors |>
  dplyr::filter(quantity %in% c(as.character(min(span)), as.character(max(span)), "change")) |>
  dplyr::mutate(
    term = definition_labels[definition],
    column = dplyr::recode(quantity, change = "Change")
  ) |>
  dplyr::select(column, term, estimate, se) |>
  write_estimates(file.path(table_dir, "definitions_anchors.tex"))

# Cable estimates describe only the archived programs. Keep the original year-stratified draw for their uncertainty.
cable_channels <- c("CNN", "FNC")
all_channels <- survey::svydesign(ids = ~1, strata = ~year, weights = ~w_airtime, data = outcomes)
cable <- subset(all_channels, !special & channel %in% cable_channels)
coded_cable <- subset(cable, coded)
cable_shares <- purrr::map(c("political_relevance", "societal_focus"), \(o) {
  share_by(coded_cable, o, "channel", "w_airtime")
}) |>
  purrr::list_rbind() |>
  dplyr::mutate(interval = paste0(fmt_share(estimate), " (", fmt_share(lower), "--", fmt_share(upper), ")")) |>
  dplyr::select(channel = group, outcome, interval) |>
  tidyr::pivot_wider(names_from = outcome, values_from = interval)
cable$variables |>
  dplyr::summarise(years = paste(min(year), max(year), sep = "--"), sampled = dplyr::n(),
                   coded = sum(coded), .by = channel) |>
  dplyr::inner_join(cable_shares, by = "channel", relationship = "one-to-one") |>
  dplyr::arrange(channel) |>
  dplyr::mutate(channel = dplyr::recode(channel, FNC = "Fox News")) |>
  write_data_table(file.path(table_dir, "cable_coverage.tex"),
                   c("Channel", "First--last draw", "Sampled", "Coded", "Public affairs", "Explains social context"),
                   "llrrrr")
