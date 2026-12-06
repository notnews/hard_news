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
main_three <- soft_like |>
  dplyr::filter(definition %in% definition_labels[c("d1_posterior_coded", "d2_nonpolitical", "d3_soft")])
save_evidence(plot_panel(main_three, "Share of airtime"), "definitions_main")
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
write_macros(c(
  altNonpoliticalYA = fmt_share(pick("d2_nonpolitical", min(span))),
  altNonpoliticalYF = fmt_share(pick("d2_nonpolitical", max(span))),
  altNonpoliticalChange = fmt_share(pick("d2_nonpolitical", "change")),
  altNonpoliticalChangeSe = fmt_share(pick("d2_nonpolitical", "change", "se")),
  altNeitherYA = fmt_share(pick("d3_soft", min(span))), altNeitherYF = fmt_share(pick("d3_soft", max(span))),
  altNeitherChange = fmt_share(pick("d3_soft", "change")),
  altNeitherChangeSe = fmt_share(pick("d3_soft", "change", "se")),
  altNoSocietalYA = fmt_share(pick("d4_nosocietal", min(span))),
  altNoSocietalYF = fmt_share(pick("d4_nosocietal", max(span))),
  altNoSocietalChange = fmt_share(pick("d4_nosocietal", "change")),
  altNoSocietalChangeSe = fmt_share(pick("d4_nosocietal", "change", "se")),
  altOneAxisYA = fmt_share(pick("d3_discordant", min(span))),
  altOneAxisYF = fmt_share(pick("d3_discordant", max(span))),
  altUncodedYA = fmt_share(pick("d3_uncoded", min(span))), altUncodedYF = fmt_share(pick("d3_uncoded", max(span))),
  altModelSoftYA = fmt_share(pick("d1_soft", min(span))), altModelSoftYF = fmt_share(pick("d1_soft", max(span))),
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
