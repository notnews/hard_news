prepared <- readRDS(prepared_data_file)
segments <- prepared$segments
estimates <- list()

# Sample composition.
estimates$samples <- segments |>
  dplyr::count(channel, special, name = "n") |>
  dplyr::mutate(domain = channel %in% networks & !special)

# How the three codings were combined, and how the rebuilt labels compare with the 2020 file.
domain <- segments |> dplyr::filter(domain)
estimates$majority <- dplyr::bind_rows(
  domain |> dplyr::count(variable = "news", label = dplyr::coalesce(news, "unlabelled")),
  domain |> dplyr::count(variable = "geography", label = dplyr::coalesce(geography, "unlabelled"))
)
estimates$majority_comparison <- tibble::tibble(
  variable = c("news", "geography"),
  agree_with_2020 = c(
    sum(dplyr::coalesce(
      segments$news == segments$news_committed, is.na(segments$news) & is.na(segments$news_committed)
    )),
    sum(dplyr::coalesce(
      segments$geography == segments$geography_committed,
      is.na(segments$geography) & is.na(segments$geography_committed)
    ))
  ),
  n = nrow(segments)
)

# Coder reliability and gold-standard accuracy.
estimates$reliability <- reliability_table(prepared$judgments)
estimates$gold_accuracy <- gold_accuracy(prepared$gold)
estimates$coders <- coder_table(prepared$judgments, prepared$gold)

# Sampling weights: what the archive's duration field looked like and what the analysis uses instead.
estimates$durations <- segments |>
  dplyr::group_by(duration_class, duration_source) |>
  dplyr::summarise(
    n = dplyr::n(), median_weight = stats::median(weight), median_duration = stats::median(duration),
    median_pi = stats::median(pi), .groups = "drop"
  )
estimates$frame <- segments |>
  dplyr::group_by(year) |>
  dplyr::summarise(
    n_frame = dplyr::first(n_frame), sum_weight = dplyr::first(sum_weight), theta = dplyr::first(theta),
    pi_min = min(pi), pi_median = stats::median(pi), pi_max = max(pi), n_pi_over_half = sum(pi > 0.5),
    ht_population = sum(1 / pi), n_domain = sum(domain),
    n_effective_segment = kish_n(w_segment[domain]), n_effective_airtime = kish_n(w_airtime[domain]),
    .groups = "drop"
  )

# The measurement model: which pooling predicts the held-out gold keys, the fitted confusion matrices, and the
# LLM's accuracy on the gold items it coded.
gold_single <- gold_single_labels(prepared$gold_items, prepared$judgments)
estimates$measurement_models <- dplyr::bind_rows(
  compare_measurement_models(prepared$judgments, gold_single, "news", segments),
  compare_measurement_models(prepared$judgments, gold_single, "geography", segments)
)
estimates$confusion <- purrr::map(c("news", "geography"), \(v) {
  long <- ratings_long(prepared$judgments, v, llm = prepared$llm_sample, gold = gold_single)
  confusion_table(fit_dawid_skene(long), long) |> dplyr::mutate(variable = v, .before = 1)
}) |>
  purrr::list_rbind()
llm_gold <- prepared$gold_items |>
  dplyr::transmute(sample_id, news_key = split_gold(hard_news_gold), geography_key = split_gold(geography_gold)) |>
  dplyr::inner_join(prepared$llm_sample, by = "sample_id") |>
  dplyr::filter(llm_status %in% c("classified", "evidence_not_in_text"))
estimates$llm_gold <- tibble::tibble(
  variable = c("news", "geography"),
  correct = c(
    sum(gold_correct(paste0(llm_gold$news, "_news"), llm_gold$news_key)),
    sum(gold_correct(llm_gold$geography, llm_gold$geography_key))
  ),
  n = nrow(llm_gold)
) |>
  dplyr::mutate(accuracy = correct / n)
estimates$llm_sample_status <- prepared$llm_sample |>
  dplyr::count(llm_status, name = "n")

# Shares of soft news and of each geographic focus, by period, year and channel, for both estimands, from the
# measurement model's posteriors and from the majority labels.
segments <- segments |> dplyr::mutate(channel_period = paste(channel, period, sep = ":"))
estimates$shares <- share_table(segments)

# Sensitivity: the segments whose durations had to be imputed carry no information about airtime.
estimates$shares_no_imputed <- segments |>
  dplyr::filter(duration_source != "imputed") |>
  share_table() |>
  dplyr::filter(by == "period")

# Change over time: a design-weighted spline of each outcome on year within the span of stable archive coverage,
# read at the anchor years; sensitivity to the spline's flexibility, to the full 1968-2019 span (pooled and with
# the networks weighted equally), and to the majority labels; a local-linear smoother as a second route.
span <- stable_span(prepared$channel_year)
anchors <- c(min(span), interior_anchors, max(span))
full_anchors <- c(first_year, interior_anchors, last_year)
designs <- list(
  stable = \(e) subset(news_design(segments, e), year %in% span),
  full = \(e) news_design(segments, e),
  balanced = \(e) balance_channels(news_design(segments, e))
)
curve_rows <- function(span_name, estimand, method, outcome, df) {
  design <- designs[[span_name]](estimand)
  col <- outcome_column(outcome, method)
  yrs <- if (span_name == "stable") span else first_year:last_year
  curve <- fit_curve(design, col, df, yrs)
  at <- anchor_table(curve, if (span_name == "stable") anchors else full_anchors)
  tibble::tibble(
    span = span_name, estimand, method, outcome, df,
    curve = list(as.data.frame(curve)), anchors = list(at)
  )
}
grid <- dplyr::bind_rows(
  tidyr::expand_grid(
    span = "stable", estimand = c("airtime", "segment"), method = c("posterior", "majority"),
    outcome = names(outcome_labels), df = c(spline_df, spline_df_sensitivity)
  ),
  tidyr::expand_grid(
    span = c("full", "balanced"), estimand = "airtime", method = "posterior",
    outcome = names(outcome_labels), df = spline_df
  )
)
fits <- purrr::pmap(grid, \(span, estimand, method, outcome, df) curve_rows(span, estimand, method, outcome, df)) |>
  purrr::list_rbind()
estimates$curves <- fits |>
  dplyr::select(-anchors) |>
  tidyr::unnest(curve)
estimates$anchors <- fits |>
  dplyr::select(-curve) |>
  tidyr::unnest(anchors)
estimates$anchors_local <- purrr::map(names(outcome_labels), \(o) {
  tibble::tibble(outcome = o, local_curve(designs$stable("airtime"), paste0("p_", o), anchors))
}) |>
  purrr::list_rbind()
estimates$channels <- purrr::map(names(outcome_labels), \(o) {
  channel_levels(designs$stable("airtime"), paste0("p_", o))
}) |>
  purrr::list_rbind() |>
  dplyr::mutate(outcome = sub("^p_", "", outcome))
# Per-channel curves for the SI figure.
estimates$curves_channel <- purrr::map(names(outcome_labels), \(o) {
  purrr::map(networks, \(ch) {
    d <- subset(designs$stable("airtime"), channel == ch)
    fit_curve(d, paste0("p_", o), spline_df, span) |> dplyr::mutate(outcome = o, channel = ch)
  }) |>
    purrr::list_rbind()
}) |>
  purrr::list_rbind()
estimates$span <- tibble::tibble(first = min(span), last = max(span), n_years = length(span))

# The archive-corrected yearly series, where it covers enough of the span, gets the same curve and anchors.
ppi_yearly <- ppi_table(prepared$frame, segments, prepared$llm_labels)
archive_curves <- purrr::map(names(outcome_labels), \(o) {
  points <- ppi_yearly |> dplyr::filter(estimand == "airtime", outcome == o, year %in% span)
  curve <- fit_curve_points(points, spline_df, span)
  if (is.null(curve)) {
    return(NULL)
  }
  # Computed before tibble(), whose own `curve` column would otherwise mask the fitted curve.
  at <- anchor_table(curve, anchors)
  tibble::tibble(
    span = "stable", estimand = "airtime", method = "archive", outcome = o, df = spline_df,
    curve = list(as.data.frame(curve)), anchors = list(at)
  )
}) |>
  purrr::list_rbind()
if (nrow(archive_curves) > 0) {
  estimates$curves <- dplyr::bind_rows(
    estimates$curves, tidyr::unnest(dplyr::select(archive_curves, -"anchors"), curve)
  )
  estimates$anchors <- dplyr::bind_rows(
    estimates$anchors, tidyr::unnest(dplyr::select(archive_curves, -"curve"), anchors)
  )
}

# Yearly shares from the LLM's archive codes corrected by the sample, for the years the archive run covers.
estimates$shares_year_ppi <- ppi_yearly
predictions <- llm_predictions(prepared$llm_labels)
frame_pred <- dplyr::left_join(prepared$frame, dplyr::select(predictions, -sample_id), by = "archive_row")
segments_pred <- segments |>
  dplyr::left_join(dplyr::select(dplyr::filter(predictions, !is.na(sample_id)), -archive_row), by = "sample_id")
estimates$shares_year_ppi_balanced <- purrr::map(names(outcome_labels), \(o) {
  ppi_shares_balanced(frame_pred, segments_pred, paste0("p_", o), paste0("f_", o)) |>
    dplyr::mutate(outcome = o)
}) |>
  purrr::list_rbind()

# Archive composition for the data section.
estimates$archive_channel_year <- prepared$channel_year |>
  dplyr::filter(!special, year <= last_year) |>
  dplyr::transmute(year, channel, hours = sum_duration / 3600)

# Segment-level inputs for the duration figure and the sample-composition figure.
estimates$segment_durations <- segments |>
  dplyr::select(sample_id, year, channel, special, weight, duration, duration_class, duration_source, pi)
estimates$sample_channel_year <- segments |>
  dplyr::filter(!special) |>
  dplyr::count(year, channel, name = "n_segments")

# Segments whose coders mostly called the item not clear are unlabelled; count them separately.
wide <- prepared$judgments |>
  dplyr::select(sample_id, position, news, geography) |>
  tidyr::pivot_wider(names_from = position, values_from = c(news, geography)) |>
  dplyr::semi_join(domain, by = "sample_id")
estimates$not_clear <- tibble::tibble(
  variable = c("news", "geography"),
  n_not_clear_majority = c(
    sum(rowSums(wide[, c("news_1", "news_2", "news_3")] == "not_clear") >= 2),
    sum(rowSums(wide[, c("geography_1", "geography_2", "geography_3")] == "not_clear") >= 2)
  )
)

saveRDS(estimates, estimates_file)
