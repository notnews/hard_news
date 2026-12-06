prepared <- readRDS(prepared_data_file)
est <- readRDS(estimates_file)
segments <- prepared$segments
domain <- segments |> dplyr::filter(domain)
anchors <- est$anchors
channels <- est$channels
span_table <- est$span
confusion <- est$confusion
measurement_models <- est$measurement_models
llm_gold <- est$llm_gold
llm_status <- est$llm_sample_status
reliability <- est$reliability
gold <- est$gold_accuracy
coders <- est$coders
frame <- est$frame
# The archive's 2020-2025 extension sits in the frame but carries no sample; the paper's counts describe the
# sampled years.
sampled_totals <- prepared$totals[!is.na(prepared$totals$broadcasts_in_year_reported), ]
quantity_labels <- c(change = "Change over the span", per_decade = "Change per decade")
is_recent <- \(quantity) stringr::str_starts(quantity, "change_from_")
method_column_labels <- c(
  soft_majority = "Soft, majority", soft_posterior = "Soft, model",
  soft_archive = "Soft, archive",
  local_majority = "Local, majority", local_posterior = "Local, model", local_archive = "Local, archive"
)

# Sample composition.
est$samples |>
  dplyr::mutate(programme = ifelse(special, "Special", "Evening news")) |>
  dplyr::select(channel, programme, n) |>
  tidyr::pivot_wider(names_from = programme, values_from = n, values_fill = 0) |>
  dplyr::arrange(dplyr::desc(`Evening news`)) |>
  dplyr::mutate(n = count(`Evening news`), s = count(Special)) |>
  dplyr::select(channel, n, s) |>
  write_data_table(file.path(table_dir, "samples.tex"), c("Channel", "Evening news", "Specials"), "lrr")

# Shares at the anchor years from the fitted curve, with the change over the span, one table per estimand.
anchor_cells <- function(e, m, df = spline_df, span_name = "stable") {
  anchors |>
    dplyr::filter(estimand == e, method == m, span == span_name, df == !!df, !is_recent(quantity)) |>
    dplyr::mutate(term = dplyr::coalesce(quantity_labels[quantity], quantity), column = outcome_labels[outcome]) |>
    dplyr::select(column, term, estimate, se)
}
for (e in c("airtime", "segment")) {
  write_estimates(anchor_cells(e, "posterior"), file.path(table_dir, paste0("anchors_", e, ".tex")))
}

# Soft and local news at the anchor years under each way of reading the votes, as shares of airtime.
anchors |>
  dplyr::filter(
    estimand == "airtime", span == "stable", df == spline_df, outcome %in% c("soft", "local"), !is_recent(quantity)
  ) |>
  dplyr::mutate(
    term = dplyr::coalesce(quantity_labels[quantity], quantity),
    column = factor(method_column_labels[paste(outcome, method, sep = "_")], levels = method_column_labels)
  ) |>
  dplyr::arrange(column) |>
  dplyr::select(column, term, estimate, se) |>
  write_estimates(file.path(table_dir, "anchors_methods.tex"))

# Sensitivity of the soft and local anchors: spline flexibility, the full span, and the local-linear smoother.
ends <- as.character(c(span_table$first, span_table$last))
full_ends <- as.character(c(first_year, last_year))
span_label <- paste0(span_table$first, "--", span_table$last)
full_labels <- c(
  full = "Spline, 4 d.f., 1968--2019, archive composition",
  balanced = "Spline, 4 d.f., 1968--2019, networks weighted equally"
)
dplyr::bind_rows(
  anchors |>
    dplyr::filter(estimand == "airtime", method == "posterior", span == "stable", quantity %in% ends) |>
    dplyr::mutate(term = paste0("Spline, ", df, " d.f., ", span_label)),
  anchors |>
    dplyr::filter(
      estimand == "airtime", method == "posterior", span %in% names(full_labels), quantity %in% full_ends
    ) |>
    dplyr::mutate(term = full_labels[span]),
  est$anchors_local |>
    dplyr::filter(year %in% c(span_table$first, span_table$last)) |>
    dplyr::transmute(
      outcome,
      quantity = as.character(year), estimate = fitted, se = NA_real_,
      term = paste0("Local linear, ", span_label)
    )
) |>
  dplyr::filter(outcome %in% c("soft", "local")) |>
  dplyr::mutate(
    end = ifelse(quantity %in% c(ends[1], full_ends[1]), "first year", "last year"),
    column = factor(
      paste0(outcome_labels[outcome], ", ", end),
      levels = paste0(rep(outcome_labels[c("soft", "local")], each = 2), ", ", c("first year", "last year"))
    )
  ) |>
  dplyr::arrange(column) |>
  dplyr::select(column, term, estimate, se) |>
  write_estimates(file.path(table_dir, "anchors_sensitivity.tex"))

# Channel differences in level from the common curve.
channels |>
  dplyr::mutate(column = factor(outcome_labels[outcome], levels = outcome_labels)) |>
  dplyr::arrange(column) |>
  dplyr::select(column, term = channel, estimate, se) |>
  write_estimates(file.path(table_dir, "channels.tex"))

# Period means, descriptive, under both ways of reading the votes.
est$shares |>
  dplyr::filter(by == "period", estimand == "airtime", outcome %in% c("soft", "local")) |>
  dplyr::mutate(
    column = factor(method_column_labels[paste(outcome, method, sep = "_")], levels = method_column_labels)
  ) |>
  dplyr::arrange(column) |>
  dplyr::select(column, term = group, estimate, se) |>
  write_estimates(file.path(table_dir, "periods.tex"))

# Confusion matrices: how often each rater gives each answer for each true class.
confusion |>
  dplyr::filter(rater %in% c("human", "llm")) |>
  dplyr::mutate(
    rater = dplyr::recode(rater, human = "Human coder", llm = "LLM"), cell = fmt_probability(probability),
    truth = dplyr::recode(truth,
      hard = "Hard", soft = "Soft", not_clear = "Not clear", local = "Local",
      national = "National", international = "International"
    )
  ) |>
  dplyr::select(variable, rater, truth, answer, cell) |>
  tidyr::pivot_wider(names_from = answer, values_from = cell) |>
  dplyr::arrange(factor(variable, levels = c("news", "geography")), rater) |>
  dplyr::mutate(dplyr::across(dplyr::everything(), \(x) dplyr::coalesce(as.character(x), "--"))) |>
  dplyr::select(rater, truth, hard, soft, local, national, international, not_clear) |>
  write_data_table(
    file.path(table_dir, "confusion.tex"),
    c("Rater", "True class", "Hard", "Soft", "Local", "National", "International", "Not clear"), "llrrrrrr"
  )

# Which measurement model predicts the held-out gold keys.
measurement_models |>
  dplyr::mutate(
    model = dplyr::recode(model,
      dawid_skene_shared = "Dawid--Skene, one confusion matrix for all coders",
      dawid_skene_per_coder = "Dawid--Skene, one confusion matrix per coder", majority = "Majority label"
    ),
    log_loss = fmt_statistic(log_loss), accuracy = fmt_share(accuracy)
  ) |>
  dplyr::select(variable, model, n_gold, log_loss, accuracy) |>
  write_data_table(
    file.path(table_dir, "measurement_models.tex"),
    c("Variable", "Model", "Gold items", "Log loss", "Accuracy"), "llrrr"
  )

# Reliability.
reliability |>
  dplyr::filter(sample == "all") |>
  dplyr::mutate(
    value = ifelse(measure %in% c("pairwise", "unanimous"), paste0(fmt_share(value), "\\%"), fmt_statistic(value)),
    measure = dplyr::recode(measure,
      pairwise = "Pairwise agreement", unanimous = "All three coders agree",
      fleiss_kappa = "Fleiss's $\\kappa$", krippendorff_alpha = "Krippendorff's $\\alpha$"
    )
  ) |>
  dplyr::select(measure, variable, value) |>
  tidyr::pivot_wider(names_from = variable, values_from = value) |>
  write_data_table(file.path(table_dir, "reliability.tex"), c("", "Politics", "Geography"), "lrr")

# Durations.
est$durations |>
  dplyr::mutate(
    class = duration_class_labels[duration_class],
    source = dplyr::recode(duration_source,
      archive_field = "Archive field", printed_range = "Printed range", imputed = "Imputed"
    ),
    n = count(n), w = count(round(median_weight)), d = count(round(median_duration)),
    pi = fmt_statistic(median_pi)
  ) |>
  dplyr::select(class, source, n, w, d, pi) |>
  write_data_table(
    file.path(table_dir, "durations.tex"),
    c(
      "Archive field vs. printed range", "Duration used", "Segments", "Median weight", "Median duration",
      "Median $\\pi$"
    ),
    "llrrrr"
  )

# Numbers quoted in the text.
imputation_shift <- est$shares |>
  dplyr::filter(by == "period", estimand == "airtime") |>
  dplyr::inner_join(
    est$shares_no_imputed |> dplyr::select(estimand, method, outcome, group, without = estimate),
    by = c("estimand", "method", "outcome", "group")
  )
anchor <- function(o, q, e = "airtime", m = "posterior", what = "estimate", df = spline_df, span_name = "stable") {
  anchors |>
    dplyr::filter(
      estimand == e, method == m, span == span_name, df == !!df, outcome == o, quantity == as.character(q)
    ) |>
    dplyr::pull(what)
}
level <- function(o, ch, what = "estimate") {
  channels |>
    dplyr::filter(outcome == o, channel == ch) |>
    dplyr::pull(what)
}
conf <- function(v, r, t, a) {
  confusion |>
    dplyr::filter(variable == v, rater == r, truth == t, answer == a) |>
    dplyr::pull(probability)
}
loss <- function(v, m) {
  measurement_models |>
    dplyr::filter(variable == v, model == m) |>
    dplyr::pull(log_loss)
}
rel <- function(v, m) {
  reliability |>
    dplyr::filter(variable == v, sample == "all", measure == m) |>
    dplyr::pull(value)
}
gold_of <- function(v, r) {
  gold |>
    dplyr::filter(variable == v, rule == r) |>
    dplyr::pull(accuracy)
}
judgments_per_coder <- prepared$judgments |> dplyr::count(coder)
gold_per_coder <- prepared$gold |>
  dplyr::semi_join(prepared$judgments, by = "worker_id") |>
  dplyr::count(worker_id)
channel_n <- \(ch) sum(domain$channel == ch)

values <- c(
  nSampled = count(nrow(segments)), nPerYear = sample_per_year, yearFirst = first_year, yearLast = last_year,
  nNetwork = count(nrow(domain)), nABC = count(channel_n("ABC")), nCBS = count(channel_n("CBS")),
  nNBC = count(channel_n("NBC")), nSpecialNetwork = count(sum(segments$network & segments$special)),
  nArchiveSegments = count(sum(sampled_totals$n_all)),
  nFrameMin = count(min(sampled_totals$n_frame)), nFrameMax = count(max(sampled_totals$n_frame)),
  nCoders = count(nrow(coders)), nJudgments = count(nrow(prepared$judgments)),
  judgmentsMin = min(judgments_per_coder$n), judgmentsMax = count(max(judgments_per_coder$n)),
  judgmentsMean = fmt_ratio(mean(judgments_per_coder$n)),
  nGoldItems = count(nrow(prepared$gold_items)), goldMin = min(gold_per_coder$n),
  goldNews = fmt_share(gold_of("news", "any_accepted")), goldGeo = fmt_share(gold_of("geography", "any_accepted")),
  nCodersBelowEighty = sum(coders$gold_news < 0.8 | coders$gold_geography < 0.8),
  pairNews = fmt_probability(rel("news", "pairwise")), pairGeo = fmt_probability(rel("geography", "pairwise")),
  unanNews = fmt_probability(rel("news", "unanimous")), unanGeo = fmt_probability(rel("geography", "unanimous")),
  kappaNews = fmt_statistic(rel("news", "fleiss_kappa")), kappaGeo = fmt_statistic(rel("geography", "fleiss_kappa")),
  alphaNews = fmt_statistic(rel("news", "krippendorff_alpha")),
  alphaGeo = fmt_statistic(rel("geography", "krippendorff_alpha")),
  nNewsUnlabelled = sum(is.na(domain$news)), nGeoUnlabelled = sum(is.na(domain$geography)),
  nNewsNotClear = est$not_clear$n_not_clear_majority[est$not_clear$variable == "news"],
  nGeoNotClear = est$not_clear$n_not_clear_majority[est$not_clear$variable == "geography"],
  nWrapped = count(sum(segments$duration_class == "wrapped")),
  nOffset = count(sum(segments$duration_class == "offset")),
  nOtherRange = count(sum(segments$duration_class == "other")),
  nFieldCorrupt = count(sum(segments$weight > max_duration & !segments$special)),
  nImputed = count(sum(segments$duration_source == "imputed")),
  nPrintedRange = count(sum(segments$duration_source == "printed_range")),
  shareWeightOverHour = fmt_probability(mean(segments$weight > 3600)),
  medianDurationMinutes = fmt_ratio(stats::median(segments$duration) / 60),
  nPiOverHalf = count(sum(segments$pi > 0.5)),
  imputedMaxShift = fmt_statistic(100 * max(abs(imputation_shift$estimate - imputation_shift$without))),
  htRatioMin = fmt_statistic(min(frame$ht_population / frame$n_frame)),
  htRatioMax = fmt_statistic(max(frame$ht_population / frame$n_frame)),
  essAirtimeMin = fmt_ratio(min(frame$n_effective_airtime)), essSegmentMin = fmt_ratio(min(frame$n_effective_segment)),
  wrappedWeightShare = fmt_share(sum(domain$w_airtime[domain$pi > 0.5]) / sum(domain$w_airtime)),
  nDomainYearMin = count(min(frame$n_domain)), nDomainYearMax = count(max(frame$n_domain)),
  stableFirst = span_table$first, stableLast = span_table$last, nStableYears = span_table$n_years,
  humanSoftRecall = fmt_probability(conf("news", "human", "soft", "soft")),
  humanHardRecall = fmt_probability(conf("news", "human", "hard", "hard")),
  humanLocalRecall = fmt_probability(conf("geography", "human", "local", "local")),
  llmSoftRecall = fmt_probability(conf("news", "llm", "soft", "soft")),
  llmHardRecall = fmt_probability(conf("news", "llm", "hard", "hard")),
  llmLocalRecall = fmt_probability(conf("geography", "llm", "local", "local")),
  llmGoldNews = fmt_share(llm_gold$accuracy[llm_gold$variable == "news"]),
  llmGoldGeo = fmt_share(llm_gold$accuracy[llm_gold$variable == "geography"]),
  nLlmGold = count(llm_gold$n[1]),
  nLlmSampleCoded = count(sum(!is.na(prepared$llm_sample$news) & !is.na(prepared$llm_sample$geography))),
  piMaxGap = fmt_statistic(100 * max(abs(prepared$pi_check$pi_formula - prepared$pi_check$pi_monte_carlo))),
  logLossShared = fmt_statistic(loss("news", "dawid_skene_shared")),
  logLossPerCoder = fmt_statistic(loss("news", "dawid_skene_per_coder")),
  logLossMajority = fmt_statistic(loss("news", "majority")),
  nYearsPpi = count(sum(unique(est$shares_year_ppi$year) %in% span_table$first:span_table$last)),
  nFrameNetwork = count(sum(
    prepared$frame$channel %in% networks & !prepared$frame$special & prepared$frame$year %in% sampled_totals$year
  ))
)
anchor_years <- c(span_table$first, interior_anchors, span_table$last)
anchor_code <- stats::setNames(anchor_years, LETTERS[seq_along(anchor_years)])
for (code in names(anchor_code)) {
  values[[paste0("anchor", code)]] <- anchor_code[[code]]
  for (o in names(outcome_labels)) {
    values[[paste0(o, "Y", code)]] <- fmt_share(anchor(o, anchor_code[[code]]))
    values[[paste0(o, "Y", code, "Archive")]] <- fmt_share(anchor(o, anchor_code[[code]], m = "archive"))
  }
}
first <- names(anchor_code)[1]
last <- names(anchor_code)[length(anchor_code)]
bound <- \(o, q, sign, ...) fmt_share(anchor(o, q, ...) + sign * 1.96 * anchor(o, q, what = "se", ...))
for (o in names(outcome_labels)) {
  values[[paste0(o, "Y", first, "Lo")]] <- bound(o, span_table$first, -1)
  values[[paste0(o, "Y", first, "Hi")]] <- bound(o, span_table$first, 1)
  values[[paste0(o, "Y", last, "Lo")]] <- bound(o, span_table$last, -1)
  values[[paste0(o, "Y", last, "Hi")]] <- bound(o, span_table$last, 1)
  values[[paste0(o, "Change")]] <- signed(anchor(o, "change"))
  values[[paste0(o, "ChangeSe")]] <- fmt_share(anchor(o, "change", what = "se"))
}
benchmark <- function(o, e) {
  est$curves |>
    dplyr::filter(
      estimand == e, method == "posterior", span == "stable", df == spline_df, outcome == o, year == benchmark_year
    ) |>
    dplyr::pull(fitted)
}
values <- c(
  values,
  benchmarkYear = benchmark_year,
  softBenchmark = fmt_share(benchmark("soft", "segment")),
  internationalBenchmark = fmt_share(benchmark("international", "segment")),
  softBenchmarkAirtime = fmt_share(benchmark("soft", "airtime")),
  internationalBenchmarkAirtime = fmt_share(benchmark("international", "airtime")),
  localChangeRecent = signed(anchor("local", paste0("change_from_", interior_anchors[3]))),
  localChangeRecentSe = fmt_share(anchor("local", paste0("change_from_", interior_anchors[3]), what = "se")),
  localChangeRecentArchive = signed(anchor("local", paste0("change_from_", interior_anchors[3]), m = "archive")),
  localChangeRecentArchiveSe = fmt_share(
    anchor("local", paste0("change_from_", interior_anchors[3]), m = "archive", what = "se")
  ),
  softChangeArchive = signed(anchor("soft", "change", m = "archive")),
  softChangeArchiveSe = fmt_share(anchor("soft", "change", m = "archive", what = "se")),
  softPerDecade = signed(anchor("soft", "per_decade")),
  softPerDecadeSe = fmt_share(anchor("soft", "per_decade", what = "se")),
  softCBS = signed(level("soft", "CBS")), softCBSSe = fmt_share(level("soft", "CBS", "se")),
  softNBC = signed(level("soft", "NBC")), softNBCSe = fmt_share(level("soft", "NBC", "se"))
)
values <- c(
  values,
  softYAMajority = fmt_share(anchor("soft", span_table$first, m = "majority")),
  softYFMajority = fmt_share(anchor("soft", span_table$last, m = "majority")),
  softChangeMajority = signed(anchor("soft", "change", m = "majority")),
  localYAMajority = fmt_share(anchor("local", span_table$first, m = "majority")),
  localYFMajority = fmt_share(anchor("local", span_table$last, m = "majority")),
  softYFdfThree = fmt_share(anchor("soft", span_table$last, df = spline_df_sensitivity[1])),
  softYFdfSix = fmt_share(anchor("soft", span_table$last, df = spline_df_sensitivity[2])),
  softYFLocal = fmt_share(
    est$anchors_local$fitted[est$anchors_local$outcome == "soft" & est$anchors_local$year == span_table$last]
  ),
  softYFSeg = fmt_share(anchor("soft", span_table$last, e = "segment")),
  softFullLast = fmt_share(anchor("soft", last_year, span_name = "full")),
  softFullLastBalanced = fmt_share(anchor("soft", last_year, span_name = "balanced")),
  localFullLast = fmt_share(anchor("local", last_year, span_name = "full")),
  localFullLastBalanced = fmt_share(anchor("local", last_year, span_name = "balanced")),
  softRatio = fmt_ratio(anchor("soft", span_table$last) / anchor("soft", span_table$first)),
  softRatioArchive = fmt_ratio(
    anchor("soft", span_table$last, m = "archive") / anchor("soft", span_table$first, m = "archive")
  ),
  softRatioMajority = fmt_ratio(
    anchor("soft", span_table$last, m = "majority") / anchor("soft", span_table$first, m = "majority")
  )
)
write_macros(values, file.path(table_dir, "macros.tex"))

writeLines(paste0(
  "\\newcommand{\\TableStyle}{\\", table_style$font_size,
  "\\setlength{\\tabcolsep}{", table_style$column_padding,
  "}\\renewcommand{\\arraystretch}{", table_style$row_stretch, "}}"
), file.path(table_dir, "style.tex"))
