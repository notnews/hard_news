est <- readRDS(estimates_file)
shares <- est$shares |>
  dplyr::mutate(outcome = factor(outcome_labels[outcome], levels = outcome_labels))
curves <- est$curves |>
  dplyr::mutate(outcome = factor(outcome_labels[outcome], levels = outcome_labels))
ppi <- est$shares_year_ppi |>
  dplyr::mutate(dplyr::across(c(year, estimate, se), as.numeric)) |>
  dplyr::mutate(
    outcome = factor(outcome_labels[outcome], levels = outcome_labels),
    lower = estimate - 1.96 * se, upper = estimate + 1.96 * se
  )
span_table <- est$span
span_shading <- ggplot2::annotate(
  "rect",
  xmin = span_table$first - 0.5, xmax = span_table$last + 0.5, ymin = -Inf, ymax = Inf, fill = "grey92", alpha = 0.6
)

# The fitted curve with its 95% band, from the measurement model and from the majority labels, over the yearly
# estimates: archive-corrected where the archive coding covers the year, otherwise the sample's yearly mean.
yearly_points <- function(e, years) {
  corrected <- ppi |> dplyr::filter(estimand == e, year %in% years)
  sample_only <- shares |>
    dplyr::filter(by == "year", estimand == e, method == "posterior") |>
    dplyr::mutate(year = as.integer(group)) |>
    dplyr::filter(year %in% years) |>
    dplyr::anti_join(corrected, by = c("year", "outcome")) |>
    dplyr::transmute(year, outcome, estimate, lower, upper, source = "sample")
  corrected <- dplyr::transmute(corrected, year, outcome, estimate, lower, upper, source = "archive")
  dplyr::bind_rows(corrected, sample_only)
}
plot_curves <- function(e, span_name, years, with_points = TRUE) {
  fitted <- curves |> dplyr::filter(estimand == e, span == span_name, df == spline_df)
  g <- ggplot2::ggplot()
  if (with_points) {
    g <- g + ggplot2::geom_pointrange(
      data = yearly_points(e, years), ggplot2::aes(year, estimate, ymin = lower, ymax = upper, shape = source),
      colour = "grey65", size = 0.15, linewidth = 0.25
    ) +
      ggplot2::scale_shape_manual(
        values = c(archive = 16, sample = 1),
        labels = c(archive = "Yearly, archive-corrected", sample = "Yearly, sample"), name = NULL
      )
  }
  g +
    ggplot2::geom_ribbon(
      data = fitted, ggplot2::aes(year, ymin = lower, ymax = upper, fill = method), alpha = 0.18
    ) +
    ggplot2::geom_line(data = fitted, ggplot2::aes(year, fitted, colour = method), linewidth = 0.7) +
    ggplot2::scale_colour_manual(values = method_colours, labels = method_labels, name = NULL) +
    ggplot2::scale_fill_manual(values = method_colours, labels = method_labels, name = NULL) +
    ggplot2::scale_x_continuous(breaks = year_breaks) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::facet_wrap(~outcome, ncol = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = estimand_labels[[e]]) +
    theme_paper()
}
stable_years <- span_table$first:span_table$last
save_evidence(plot_curves("airtime", "stable", stable_years), "shares")
save_evidence(plot_curves("segment", "stable", stable_years), "shares_segment")

# The full span, with the archive's composition and with the networks weighted equally.
full <- curves |>
  dplyr::filter(estimand == "airtime", method == "posterior", span %in% c("full", "balanced"), df == spline_df) |>
  dplyr::mutate(span = factor(span, levels = c("full", "balanced"), labels = balance_labels[c("pooled", "balanced")]))
plot_full <- ggplot2::ggplot(full, ggplot2::aes(year, fitted, colour = span, fill = span)) +
  span_shading +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), alpha = 0.15, colour = NA) +
  ggplot2::geom_line(linewidth = 0.7) +
  ggplot2::scale_colour_manual(values = c("#08519C", "#C7641E"), name = NULL) +
  ggplot2::scale_fill_manual(values = c("#08519C", "#C7641E"), name = NULL) +
  ggplot2::scale_x_continuous(breaks = year_breaks) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  ggplot2::facet_wrap(~outcome, ncol = 1, scales = "free_y") +
  ggplot2::labs(x = NULL, y = "Share of airtime") +
  theme_paper()
save_evidence(plot_full, "shares_full")

# One curve per network.
per_channel <- est$curves_channel |>
  dplyr::mutate(outcome = factor(outcome_labels[outcome], levels = outcome_labels))
plot_channels_curves <- ggplot2::ggplot(per_channel, ggplot2::aes(year, fitted, colour = channel, fill = channel)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), alpha = 0.12, colour = NA) +
  ggplot2::geom_line(linewidth = 0.6) +
  ggplot2::scale_colour_manual(values = channel_colours, name = NULL) +
  ggplot2::scale_fill_manual(values = channel_colours, name = NULL) +
  ggplot2::scale_x_continuous(breaks = year_breaks) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  ggplot2::facet_wrap(~outcome, ncol = 1, scales = "free_y") +
  ggplot2::labs(x = NULL, y = "Share of airtime") +
  theme_paper()
save_evidence(plot_channels_curves, "shares_channels")

# Soft news by channel and period, share of airtime.
channels <- shares |>
  dplyr::filter(
    by == "channel_period", estimand == "airtime", method == "posterior", outcome == outcome_labels[["soft"]]
  ) |>
  tidyr::separate_wider_delim(group, ":", names = c("channel", "period")) |>
  dplyr::mutate(period = factor(period, levels = period_labels()))
plot_channels <- channels |>
  ggplot2::ggplot(ggplot2::aes(period, estimate, ymin = lower, ymax = upper, colour = channel)) +
  ggplot2::geom_pointrange(position = ggplot2::position_dodge(width = 0.5), shape = 16, size = 0.3, linewidth = 0.45) +
  ggplot2::scale_colour_manual(values = channel_colours, name = NULL) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  ggplot2::labs(x = NULL, y = "Share of airtime that is soft news") +
  theme_paper()
save_evidence(plot_channels, "channels")

# Regular evening-news airtime indexed per year in the archive, and segments per year in the sample.
archive <- dplyr::bind_rows(
  est$archive_channel_year |> dplyr::transmute(year, channel, value = hours, where = "Archive: hours indexed"),
  est$sample_channel_year |> dplyr::transmute(year, channel, value = n_segments, where = "Sample: segments")
) |>
  dplyr::filter(channel %in% c(networks, "CNN", "FNC")) |>
  dplyr::mutate(where = factor(where, levels = c("Archive: hours indexed", "Sample: segments")))
plot_archive <- ggplot2::ggplot(archive, ggplot2::aes(year, value, colour = channel)) +
  span_shading +
  ggplot2::geom_line(linewidth = 0.5) +
  ggplot2::scale_colour_manual(values = c(channel_colours, CNN = "#C7641E", FNC = "#6A3D9A"), name = NULL) +
  ggplot2::scale_x_continuous(breaks = year_breaks) +
  ggplot2::scale_y_continuous(labels = scales::label_comma()) +
  ggplot2::facet_wrap(~where, ncol = 1, scales = "free_y") +
  ggplot2::labs(x = NULL, y = NULL) +
  theme_paper()
save_evidence(plot_archive, "archive")

# The archive's duration field, which set the sampling weights, against the duration the analysis uses.
durations <- est$segment_durations |>
  dplyr::mutate(duration_class = factor(duration_class_labels[duration_class], levels = duration_class_labels))
plot_durations <- ggplot2::ggplot(durations, ggplot2::aes(weight, duration, colour = duration_class)) +
  ggplot2::geom_abline(slope = 1, intercept = 0, colour = reference_colour, linewidth = 0.3) +
  ggplot2::geom_point(size = 0.7, alpha = 0.6) +
  ggplot2::scale_x_log10(labels = scales::label_comma()) +
  ggplot2::scale_y_log10(labels = scales::label_comma()) +
  ggplot2::scale_colour_manual(
    values = c("grey20", "#08519C", "#2C7FB8", "#C7641E", "#6A3D9A", "grey60"), name = NULL, drop = FALSE
  ) +
  ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2)) +
  ggplot2::labs(x = "Archive duration field (seconds; the sampling weight)", y = "Duration used (seconds)") +
  theme_paper()
save_evidence(plot_durations, "durations")
