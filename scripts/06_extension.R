prepared <- readRDS(prepared_data_file)
est <- readRDS(estimates_file)
segments <- prepared$segments
labels <- prepared$llm_labels
span <- stable_span(prepared$channel_year)
outcomes <- c("soft", "local")
ppi <- est$shares_year_ppi |>
  dplyr::filter(estimand == "airtime", outcome %in% outcomes) |>
  dplyr::mutate(year = as.integer(year))

# After 2019 there is no sample, so the model's share of each year is corrected by its error rates on the sample
# years closest in time; the rates drift over the decades, which is why not the whole span.
frame <- dplyr::filter(prepared$frame, year %in% extension_years)
fits <- purrr::map(outcomes, \(o) {
  cal <- calibration(segments, labels, o, calibration_years)
  list(
    rates = cal$point,
    yearly = corrected_shares(model_shares(frame, labels, o), cal),
    by_kind = corrected_shares(model_shares(frame, labels, o, c("year", "channel", "text_kind")), cal),
    drift = calibration_drift(segments, labels, o, drift_periods)
  )
})
names(fits) <- outcomes

# Out-of-time check: rates from the earlier window applied to the model's codes in the later one, year by year,
# against the paper's estimator (the model's codes corrected by the sample) for the same years.
validation <- purrr::map(outcomes, \(o) {
  cal <- calibration(segments, labels, o, validation_windows$calibrate)
  shares <- model_shares(dplyr::filter(prepared$frame, year %in% validation_windows$test), labels, o)
  corrected_shares(shares, cal) |>
    dplyr::transmute(outcome = o, year = as.integer(year), raw = q, corrected = estimate, corrected_se = se) |>
    dplyr::inner_join(dplyr::transmute(ppi, outcome, year, paper = estimate, paper_se = se), by = c("outcome", "year"))
}) |>
  purrr::list_rbind()
extension <- list(span = range(span), fits = fits, validation = validation)
saveRDS(extension, extension_file)

# Figures, table and macros need the archive run's codes for the extension years.
partial_year <- max(extension_years)
draw_figures <- function() {
  # The paper's preferred curve over the span, its yearly points in every sampled year, and the yearly shares
  # corrected by the model's error rates after the sample ends.
  curve <- est$curves |>
    dplyr::filter(estimand == "airtime", method == "archive", span == "stable", df == spline_df, outcome %in% outcomes)
  label_outcome <- \(x) factor(outcome_labels[x], levels = outcome_labels[outcomes])
  point_kinds <- c(
    span = "Yearly, archive codes corrected by the sample",
    uneven = "Same, mostly ABC: CBS and NBC thinly indexed",
    full = "Yearly, archive codes corrected by the model's error rates",
    partial = paste0(partial_year, ", January to May")
  )
  sample_points <- ppi |>
    dplyr::mutate(kind = ifelse(year > max(span), "uneven", "span"))
  after <- purrr::map(outcomes, \(o) fits[[o]]$yearly) |>
    purrr::list_rbind() |>
    dplyr::mutate(kind = ifelse(year == partial_year, "partial", "full"))
  points <- dplyr::bind_rows(sample_points, after) |>
    dplyr::mutate(
      outcome = label_outcome(outcome), lower = estimate - 1.96 * se, upper = estimate + 1.96 * se,
      kind = factor(point_kinds[kind], levels = point_kinds)
    )
  plot_extension <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = dplyr::mutate(curve, outcome = label_outcome(outcome)),
      ggplot2::aes(year, ymin = lower, ymax = upper), fill = method_colours[["posterior"]], alpha = 0.18
    ) +
    ggplot2::geom_line(
      data = dplyr::mutate(curve, outcome = label_outcome(outcome)),
      ggplot2::aes(year, fitted), colour = method_colours[["posterior"]], linewidth = 0.7
    ) +
    ggplot2::geom_pointrange(
      data = points, ggplot2::aes(year, estimate, ymin = lower, ymax = upper, colour = kind, shape = kind),
      size = 0.2, linewidth = 0.4
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c("grey55", "grey55", "#C7641E", "#C7641E"), point_kinds), name = NULL
    ) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(16, 1, 16, 1), point_kinds), name = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 1)) +
    ggplot2::scale_x_continuous(breaks = year_breaks) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::facet_wrap(~outcome, ncol = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "Share of airtime") +
    theme_paper()
  save_evidence(plot_extension, "extension")

  # The same years by network and kind of text: ABC is indexed as abstracts until 2023, CBS and NBC as transcripts.
  kinds <- purrr::map(outcomes, \(o) fits[[o]]$by_kind) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = label_outcome(outcome), lower = estimate - 1.96 * se, upper = estimate + 1.96 * se,
      text_kind = factor(text_kind, levels = c("abstract", "transcript"), labels = c("Abstract", "Transcript"))
    )
  plot_kinds <- ggplot2::ggplot(kinds, ggplot2::aes(year, estimate, ymin = lower, ymax = upper, colour = channel)) +
    ggplot2::geom_pointrange(
      ggplot2::aes(shape = text_kind),
      position = ggplot2::position_dodge(width = 0.5), size = 0.3, linewidth = 0.45
    ) +
    ggplot2::scale_colour_manual(values = channel_colours, name = NULL) +
    ggplot2::scale_shape_manual(values = c(Abstract = 16, Transcript = 2), name = NULL) +
    ggplot2::scale_x_continuous(breaks = extension_years) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::facet_wrap(~outcome, ncol = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "Share of airtime") +
    theme_paper()
  save_evidence(plot_kinds, "extension_kinds")
}

write_outputs <- function() {
  year_label <- \(y) ifelse(y == partial_year, paste0(y, " (January to May)"), as.character(y))
  after <- purrr::map(outcomes, \(o) fits[[o]]$yearly) |> purrr::list_rbind()
  gap_years <- setdiff(seq(max(span) + 1, min(extension_years) - 1), integer())
  dplyr::bind_rows(dplyr::filter(ppi, year %in% gap_years), after) |>
    dplyr::arrange(year) |>
    dplyr::transmute(column = outcome_labels[outcome], term = year_label(year), estimate, se) |>
    write_estimates(file.path(table_dir, "extension.tex"))

  # The out-of-time check, year by year.
  validation |>
    tidyr::pivot_longer(c(corrected, paper), names_to = "method", values_to = "estimate") |>
    dplyr::mutate(
      se = ifelse(method == "corrected", corrected_se, paper_se),
      column = paste0(outcome_labels[outcome], ", ", c(corrected = "corrected", paper = "paper's estimator")[method])
    ) |>
    dplyr::arrange(match(outcome, outcomes), method, year) |>
    dplyr::transmute(column, term = as.character(year), estimate, se) |>
    write_estimates(file.path(table_dir, "extension_validation.tex"))

  full_years <- setdiff(extension_years, partial_year)
  late <- utils::tail(full_years, 3)
  at <- \(o, y) after$estimate[after$outcome == o & after$year == y]
  in_years <- \(o, ys) after$estimate[after$outcome == o & after$year %in% ys]
  gap <- \(o) {
    v <- validation[validation$outcome == o, ]
    c(mean = mean(v$corrected - v$paper), raw = mean(v$raw - v$paper), max = max(abs(v$corrected - v$paper)))
  }
  values <- c(
    extFirst = min(extension_years), extLastFull = max(full_years), extPartial = partial_year,
    extLateFirst = min(late), extLateLast = max(late), gapFirst = min(gap_years), gapLast = max(gap_years),
    calibrationFirst = min(calibration_years), calibrationLast = max(calibration_years),
    validationCalFirst = min(validation_windows$calibrate), validationCalLast = max(validation_windows$calibrate),
    validationFirst = min(validation_windows$test), validationLast = max(validation_windows$test),
    calibrationReplicates = calibration_replicates
  )
  values[["softExtFirst"]] <- fmt_share(at("soft", min(extension_years)))
  values[["softExtLateLo"]] <- fmt_share(min(in_years("soft", late)))
  values[["softExtLateHi"]] <- fmt_share(max(in_years("soft", late)))
  values[["localExtLo"]] <- fmt_share(min(in_years("local", full_years)))
  values[["localExtHi"]] <- fmt_share(max(in_years("local", full_years)))
  for (o in outcomes) {
    # The text reports the drift in the false-positive rate, the rate that moves.
    d <- fits[[o]]$drift
    for (k in seq_along(drift_periods)) {
      period <- d[d$first == min(drift_periods[[k]]), ]
      values[[paste0(o, "FprPeriod", k)]] <- fmt_share(period$estimate[period$quantity == "fpr"])
    }
    g <- gap(o)
    values[[paste0(o, "ValGap")]] <- signed(g[["mean"]])
    values[[paste0(o, "ValGapRaw")]] <- signed(g[["raw"]])
    values[[paste0(o, "ValGapMax")]] <- fmt_share(g[["max"]])
  }
  for (k in seq_along(drift_periods)) {
    values[[paste0("periodFirst", k)]] <- min(drift_periods[[k]])
    values[[paste0("periodLast", k)]] <- max(drift_periods[[k]])
  }
  write_macros(values, file.path(table_dir, "macros_extension.tex"))
}
if (nrow(fits[[1]]$yearly) > 0) {
  draw_figures()
  write_outputs()
}
