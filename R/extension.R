# Shares for years the sample does not reach. The language model codes every network segment; its error rates,
# measured on the sampled segments against the measurement model's posterior, convert the share of airtime it
# calls soft (q) into an estimate of the true share:
#   share = (q - false-positive rate) / (sensitivity - false-positive rate)
# Both rates are airtime-weighted ratios over the sample, and their uncertainty comes from bootstrap replicates of
# the sample design; q is a census quantity. The estimate assumes the model's error rates where it is applied are
# those where they were measured, which `calibration_drift` and an out-of-time comparison test.

# The model's share of network evening-news airtime per year, with the kind of text it read.
model_shares <- function(frame, labels, outcome, by = "year") {
  preds <- llm_predictions(labels) |> dplyr::select(-sample_id)
  f <- paste0("f_", outcome)
  frame |>
    dplyr::filter(channel %in% networks, !special) |>
    dplyr::inner_join(preds, by = "archive_row") |>
    dplyr::filter(!is.na(.data[[f]])) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      q = sum(duration * .data[[f]]) / sum(duration), n = dplyr::n(), hours = sum(duration) / 3600,
      .groups = "drop"
    ) |>
    dplyr::mutate(outcome = outcome)
}

# Sensitivity and false-positive rate of the model's code for one outcome, from the sampled network segments in
# `years`, with bootstrap replicates.
calibration <- function(segments, labels, outcome, years, replicates = calibration_replicates, seed = 20201001) {
  preds <- llm_predictions(labels) |>
    dplyr::filter(!is.na(sample_id)) |>
    dplyr::select(-archive_row)
  f <- paste0("f_", outcome)
  p <- paste0("p_", outcome)
  data <- segments |>
    dplyr::left_join(preds, by = "sample_id") |>
    dplyr::mutate(use = domain & year %in% years & !is.na(.data[[f]]), f = .data[[f]], p = .data[[p]])
  set.seed(seed)
  design <- survey::as.svrepdesign(
    survey::svydesign(ids = ~1, strata = ~year, weights = ~w_airtime, data = data),
    type = "bootstrap", replicates = replicates
  )
  design <- subset(design, use)
  rates <- function(w, d) {
    c(sens = sum(w * d$p * d$f) / sum(w * d$p), fpr = sum(w * (1 - d$p) * d$f) / sum(w * (1 - d$p)))
  }
  est <- survey::withReplicates(design, rates, return.replicates = TRUE)
  list(
    outcome = outcome, years = range(years), n = sum(data$use),
    point = stats::coef(est), replicates = est$replicates, scale = design$scale, rscales = design$rscales
  )
}

# Corrected shares with standard errors from the calibration's replicates.
corrected_shares <- function(shares, cal) {
  correct <- \(q, r) (q - r[, "fpr"]) / (r[, "sens"] - r[, "fpr"])
  point <- matrix(cal$point, nrow = 1, dimnames = list(NULL, names(cal$point)))
  shares |>
    dplyr::mutate(
      estimate = correct(q, point),
      se = vapply(q, \(x) {
        sqrt(survey::svrVar(correct(x, cal$replicates), cal$scale, cal$rscales, mse = TRUE, coef = correct(x, point)))
      }, numeric(1))
    )
}

# Whether the model's error rates move over time: the rates measured in each half of the span.
calibration_drift <- function(segments, labels, outcome, halves) {
  purrr::map(halves, \(y) {
    cal <- calibration(segments, labels, outcome, y)
    se <- sqrt(diag(survey::svrVar(cal$replicates, cal$scale, cal$rscales, mse = TRUE, coef = cal$point)))
    tibble::tibble(
      outcome = outcome, first = min(y), last = max(y), n = cal$n,
      quantity = names(cal$point), estimate = unname(cal$point), se = unname(se)
    )
  }) |>
    purrr::list_rbind()
}
