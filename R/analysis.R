period_labels <- function(breaks = period_breaks) {
  lo <- head(breaks, -1)
  hi <- tail(breaks, -1) - 1
  paste0(lo, "--", ifelse(hi %/% 100 == lo %/% 100, substr(hi, 3, 4), hi))
}

period_of <- \(year, breaks = period_breaks) cut(year, breaks, labels = period_labels(breaks), right = FALSE)

# Outcomes, durations and sampling weights for every sampled segment. The inclusion probability uses the segment's
# own archive duration field and its year's successive-sampling parameter; the extract's per-row value is a check.
prepare_segments <- function(segments, judgments, totals, matches, llm_sample = NULL, gold_items = NULL) {
  labels <- judgments |>
    dplyr::select(sample_id, position, news, geography) |>
    tidyr::pivot_wider(names_from = position, values_from = c(news, geography)) |>
    dplyr::transmute(
      sample_id,
      news = majority_label(news_1, news_2, news_3),
      geography = majority_label(geography_1, geography_2, geography_3),
      news_unanimous = unanimous_label(news_1, news_2, news_3),
      geography_unanimous = unanimous_label(geography_1, geography_2, geography_3)
    )
  # Posterior class probabilities from the measurement model: human coders, the LLM, and the gold key as raters.
  gold <- if (is.null(gold_items)) NULL else gold_single_labels(gold_items, judgments)
  posteriors <- purrr::map(c("news", "geography"), \(v) {
    class_posteriors(fit_dawid_skene(ratings_long(judgments, v, llm = llm_sample, gold = gold)), v)
  }) |>
    purrr::reduce(dplyr::inner_join, by = "sample_id")
  llm <- if (is.null(llm_sample)) {
    tibble::tibble(sample_id = character(), news_llm = character(), geography_llm = character())
  } else {
    dplyr::transmute(llm_sample, sample_id, news_llm = news, geography_llm = geography)
  }
  segments |>
    dplyr::inner_join(labels, by = "sample_id") |>
    dplyr::inner_join(posteriors, by = "sample_id") |>
    dplyr::left_join(llm, by = "sample_id") |>
    dplyr::inner_join(dplyr::select(totals, year, theta, n_frame, sum_weight), by = "year") |>
    dplyr::inner_join(
      matches |>
        dplyr::mutate(duration_class = classify_duration(archive_duration, duration_recomputed, duration_status)) |>
        dplyr::select(sample_id, match_kind, duration_recomputed, duration_class, pi_extract = pi),
      by = "sample_id"
    ) |>
    dplyr::mutate(
      pi = inclusion_probability(weight, theta),
      duration_source = resolve_duration(weight, duration_recomputed)$source,
      duration = impute_duration(resolve_duration(weight, duration_recomputed)$duration, channel, year, special),
      w_segment = 1 / pi,
      w_airtime = duration / pi,
      soft = as.numeric(news == "soft"),
      local = as.numeric(geography == "local"),
      national = as.numeric(geography == "national"),
      international = as.numeric(geography == "international"),
      period = period_of(year),
      decade = (year - first_year) / 10,
      network = channel %in% networks,
      domain = network & !special
    ) |>
    assertr::verify(all(pi > 0 & pi <= 1)) |>
    assertr::verify(all(duration > 0))
}

# Segments were drawn independently within years, so year is the stratum. The domain of interest, regular
# network programmes, is a subset of the sample, not of the design.
news_design <- function(segments, estimand = c("airtime", "segment")) {
  estimand <- match.arg(estimand)
  w <- if (estimand == "airtime") ~w_airtime else ~w_segment
  d <- survey::svydesign(ids = ~1, strata = ~year, weights = w, data = segments)
  subset(d, domain)
}

kish_n <- \(w) sum(w)^2 / sum(w^2)

# Estimates of one outcome by one grouping, with design-based intervals and the unweighted share beside them.
share_by <- function(design, outcome, by, weight_column) {
  d <- subset(design, !is.na(design$variables[[outcome]]))
  est <- survey::svyby(stats::as.formula(paste0("~", outcome)), stats::as.formula(paste0("~", by)), d,
    survey::svymean,
    vartype = c("se", "ci")
  )
  raw <- d$variables |>
    dplyr::group_by(group = .data[[by]]) |>
    dplyr::summarise(
      n = dplyr::n(), n_effective = kish_n(.data[[weight_column]]), unweighted = mean(.data[[outcome]]),
      .groups = "drop"
    )
  tibble::tibble(
    outcome = rep(outcome, nrow(est)), by = rep(by, nrow(est)), group = as.character(est[[1]]),
    estimate = est[[2]], se = est[["se"]], lower = est[["ci_l"]], upper = est[["ci_u"]]
  ) |>
    dplyr::left_join(raw |> dplyr::mutate(group = as.character(group)), by = "group")
}

# Outcomes come in two versions: the 0/1 majority label and the posterior probability from the measurement model.
outcome_column <- \(outcome, method) if (method == "posterior") paste0("p_", outcome) else outcome

share_table <- function(segments, methods = c("posterior", "majority")) {
  purrr::map(c("airtime", "segment"), \(e) {
    design <- news_design(segments, e)
    w <- paste0("w_", e)
    purrr::map(methods, \(m) {
      purrr::map(names(outcome_labels), \(o) {
        col <- outcome_column(o, m)
        dplyr::bind_rows(
          share_by(design, col, "period", w), share_by(design, col, "year", w),
          share_by(design, col, "channel_period", w)
        ) |>
          dplyr::mutate(outcome = o, method = m)
      }) |>
        purrr::list_rbind()
    }) |>
      purrr::list_rbind() |>
      dplyr::mutate(estimand = e)
  }) |>
    purrr::list_rbind() |>
    dplyr::select(estimand, method, outcome, by, group, estimate, se, lower, upper, n, n_effective, unweighted)
}

# Prediction-powered estimates of a share for every year (Angelopoulos et al. 2023; Egami et al. 2023). The LLM's
# label is known for the whole frame; the labelled sample, drawn with known probabilities, corrects its error:
#   share of segments = mean over the frame of f + weighted mean over the sample of (y - f)
#   share of airtime  = [sum over the frame of d * f + weighted sum over the sample of d * (y - f)] / sum of d
# where f is the LLM label, y the sample outcome (a posterior or a majority label), d the duration and the weights
# are 1 / pi. The frame terms are census quantities; the sampling variance comes from the rectifier alone.
ppi_shares <- function(frame, segments, outcome, prediction, estimand = c("airtime", "segment"), min_coverage = 0.99,
                       channels = networks) {
  estimand <- match.arg(estimand)
  frame <- dplyr::filter(frame, channel %in% channels)
  segments <- dplyr::filter(segments, channel %in% channels)
  covered <- frame |>
    dplyr::filter(channel %in% networks, !special) |>
    dplyr::group_by(year) |>
    dplyr::summarise(coverage = mean(!is.na(.data[[prediction]])), .groups = "drop") |>
    dplyr::filter(coverage >= min_coverage) |>
    dplyr::pull(year)
  pop <- frame |>
    dplyr::filter(channel %in% networks, !special, year %in% covered, !is.na(.data[[prediction]])) |>
    dplyr::group_by(year) |>
    dplyr::summarise(
      n_pop = dplyr::n(), mean_f = mean(.data[[prediction]]), sum_d = sum(duration),
      sum_df = sum(duration * .data[[prediction]]), .groups = "drop"
    )
  # The design is declared on every sampled segment of the covered years and only then restricted to the domain,
  # so the variance counts the randomness in which segments fall in the domain (survey::subset keeps the design).
  sampled <- segments |>
    dplyr::filter(year %in% covered) |>
    dplyr::mutate(
      in_domain = domain & !is.na(.data[[outcome]]) & !is.na(.data[[prediction]]),
      r = ifelse(in_domain, .data[[outcome]] - .data[[prediction]], 0), dr = duration * r
    )
  lab <- dplyr::filter(sampled, in_domain)
  if (nrow(lab) == 0) {
    return(tibble::tibble(
      year = integer(), estimand = character(), outcome = character(), estimate = numeric(), se = numeric(),
      n_pop = integer(), n_sample = integer()
    ))
  }
  design <- subset(survey::svydesign(ids = ~1, strata = ~year, weights = ~w_segment, data = sampled), in_domain)
  if (estimand == "segment") {
    rc <- survey::svyby(~r, ~year, design, survey::svymean)
    pop |>
      dplyr::inner_join(tibble::tibble(year = as.integer(rc$year), rect = rc$r, se = rc$se), by = "year") |>
      dplyr::transmute(
        year, estimand, outcome,
        estimate = mean_f + rect, se, n_pop,
        n_sample = as.integer(table(lab$year)[as.character(year)])
      )
  } else {
    rc <- survey::svyby(~dr, ~year, design, survey::svytotal)
    pop |>
      dplyr::inner_join(tibble::tibble(year = as.integer(rc$year), rect = rc$dr, se_total = rc$se), by = "year") |>
      dplyr::transmute(year, estimand, outcome,
        estimate = (sum_df + rect) / sum_d, se = se_total / sum_d, n_pop,
        n_sample = as.integer(table(lab$year)[as.character(year)])
      )
  }
}

# The LLM's archive codes as 0/1 predictions of each outcome, on the frame and on the sampled segments.
# A code the model left blank predicts "not this category", as "not_clear" does. The correction is unbiased for any
# fixed prediction rule, so this costs nothing in validity, and it keeps the years in which the model leaves 1-2%
# of geography codes blank. Rows the model never coded stay absent and count against coverage.
llm_predictions <- function(labels) {
  is <- \(code, value) as.numeric(dplyr::coalesce(code == value, FALSE))
  labels |>
    dplyr::transmute(
      archive_row, sample_id,
      f_soft = is(news_llm, "soft"), f_local = is(geography_llm, "local"),
      f_national = is(geography_llm, "national"), f_international = is(geography_llm, "international")
    )
}

ppi_table <- function(frame, segments, labels) {
  preds <- llm_predictions(labels)
  frame_pred <- dplyr::left_join(frame, dplyr::select(preds, -sample_id), by = "archive_row")
  seg_pred <- segments |>
    dplyr::select(-dplyr::any_of(c("f_soft", "f_local", "f_national", "f_international"))) |>
    dplyr::left_join(preds |> dplyr::filter(!is.na(sample_id)) |> dplyr::select(-archive_row), by = "sample_id")
  purrr::map(c("airtime", "segment"), \(e) {
    purrr::map(names(outcome_labels), \(o) {
      ppi_shares(frame_pred, seg_pred, paste0("p_", o), paste0("f_", o), e) |> dplyr::mutate(outcome = o)
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()
}

# Equal weight to each network in every year: the mean of the three channel estimates.
ppi_shares_balanced <- function(frame, segments, outcome, prediction, estimand = "airtime") {
  per_channel <- purrr::map(networks, \(ch) {
    ppi_shares(frame, segments, outcome, prediction, estimand, channels = ch) |> dplyr::mutate(channel = ch)
  }) |>
    purrr::list_rbind()
  per_channel |>
    dplyr::group_by(year, estimand, outcome) |>
    dplyr::filter(dplyr::n() == length(networks)) |>
    dplyr::summarise(
      estimate = mean(estimate), se = sqrt(sum(se^2)) / length(networks), n_pop = sum(n_pop), n_sample = sum(n_sample),
      .groups = "drop"
    )
}

# Years in which every network's archive coverage is stable: each network's indexed evening-news airtime lies
# within the band around its own median over the reference years. Airtime rather than segment counts, because the
# index cuts the newer years into many short items. stable_years() returns every such year; stable_span() the
# longest gap-free run of them, which is the paper's window.
stable_years <- function(channel_year, reference = coverage_reference, band = coverage_band) {
  counts <- channel_year |>
    dplyr::filter(!special, channel %in% networks) |>
    dplyr::group_by(year, channel) |>
    dplyr::summarise(n = sum(sum_duration), .groups = "drop")
  medians <- counts |>
    dplyr::filter(year >= reference[1], year <= reference[2]) |>
    dplyr::group_by(channel) |>
    dplyr::summarise(median = stats::median(n), .groups = "drop")
  ok <- counts |>
    dplyr::inner_join(medians, by = "channel") |>
    dplyr::mutate(ratio = n / median) |>
    dplyr::group_by(year) |>
    dplyr::summarise(
      ok = dplyr::n() == length(networks) && all(ratio >= band[1] & ratio <= band[2]), .groups = "drop"
    ) |>
    dplyr::filter(ok) |>
    dplyr::pull(year)
  as.integer(ok)
}

stable_span <- function(channel_year, reference = coverage_reference, band = coverage_band) {
  ok <- stable_years(channel_year, reference, band)
  runs <- split(ok, cumsum(c(1, diff(ok) != 1)))
  longest <- runs[[which.max(lengths(runs))]]
  seq(min(longest), max(longest))
}

# Post-stratify so that each network carries one third of every year's weight (the SI's balanced series).
balance_channels <- function(design) {
  totals <- design$variables |>
    dplyr::mutate(w = stats::weights(design)) |>
    dplyr::filter(w > 0) |>
    dplyr::group_by(year) |>
    dplyr::summarise(total = sum(w), .groups = "drop")
  population <- tidyr::expand_grid(year = totals$year, channel = networks) |>
    dplyr::inner_join(totals, by = "year") |>
    dplyr::transmute(year, channel, Freq = total / length(networks))
  survey::postStratify(design, ~ year + channel, as.data.frame(population))
}

# The share as a smooth function of year: a design-weighted natural cubic spline, with the fitted curve, its
# pointwise standard errors, and the covariance of the fitted values for contrasts between years.
fit_curve <- function(design, outcome, df = spline_df, years = NULL) {
  d <- subset(design, !is.na(design$variables[[outcome]]))
  if (is.null(years)) years <- sort(unique(d$variables$year[stats::weights(d) > 0]))
  # The spline basis is built once from the data so that fitted values at new years use the same knots.
  basis <- splines::ns(d$variables$year, df = df)
  columns <- paste0("spline_", seq_len(df))
  d$variables[columns] <- as.data.frame(unclass(basis))
  fit <- survey::svyglm(stats::as.formula(paste(outcome, "~", paste(columns, collapse = " + "))), design = d)
  x <- cbind(1, stats::predict(basis, years))
  v <- x %*% stats::vcov(fit) %*% t(x)
  curve <- tibble::tibble(year = years, fitted = as.numeric(x %*% stats::coef(fit)), se = sqrt(diag(v))) |>
    dplyr::mutate(lower = fitted - 1.96 * se, upper = fitted + 1.96 * se)
  structure(curve, vcov = v, outcome = outcome, df = df)
}

# Fitted values at the anchor years, the change from the first anchor to the last, and its average per decade.
anchor_table <- function(curve, anchors) {
  v <- attr(curve, "vcov")
  i <- match(anchors, curve$year)
  if (anyNA(i)) stop("Anchor year outside the fitted span")
  first <- i[1]
  last <- i[length(i)]
  change <- curve$fitted[last] - curve$fitted[first]
  change_se <- sqrt(v[last, last] + v[first, first] - 2 * v[first, last])
  decades <- (curve$year[last] - curve$year[first]) / 10
  # The change from each interior anchor to the last year, for claims about recent decades.
  interior <- i[-c(1, length(i))]
  recent <- tibble::tibble(
    quantity = paste0("change_from_", curve$year[interior]),
    estimate = curve$fitted[last] - curve$fitted[interior],
    se = sqrt(v[last, last] + diag(v)[interior] - 2 * v[interior, last])
  )
  dplyr::bind_rows(
    tibble::tibble(quantity = as.character(anchors), estimate = curve$fitted[i], se = curve$se[i]),
    tibble::tibble(quantity = "change", estimate = change, se = change_se),
    tibble::tibble(quantity = "per_decade", estimate = change / decades, se = change_se / decades),
    recent
  )
}

# Differences in level between channels, holding the year curve common.
channel_levels <- function(design, outcome, df = spline_df) {
  d <- subset(design, !is.na(design$variables[[outcome]]))
  formula <- stats::as.formula(sprintf("%s ~ channel + splines::ns(year, df = %d)", outcome, df))
  fit <- survey::svyglm(formula, design = d)
  broom::tidy(fit) |>
    dplyr::filter(stringr::str_starts(term, "channel")) |>
    dplyr::transmute(outcome = outcome, channel = sub("^channel", "", term), estimate, se = std.error)
}

# A second route to the curve: a design-weighted local-linear smoother, read off at given years.
local_curve <- function(design, outcome, years, bandwidth = locpoly_bandwidth) {
  d <- subset(design, !is.na(design$variables[[outcome]]))
  sm <- survey::svysmooth(stats::as.formula(paste0(outcome, " ~ year")), d, method = "locpoly", bandwidth = bandwidth)
  tibble::tibble(year = years, fitted = stats::approx(sm$year$x, sm$year$y, xout = years)$y)
}

# The same spline fitted to yearly population estimates (the archive-corrected series), each weighted by the
# inverse of its variance. Needs enough covered years to support the basis.
# With `years` given, the curve is drawn only when the points cover both ends and nearly every year of them, so
# it never extrapolates.
fit_curve_points <- function(points, df = spline_df, years = NULL, minimum_years = 10, minimum_coverage = 0.9) {
  points <- dplyr::filter(points, !is.na(estimate), se > 0)
  if (nrow(points) < minimum_years) {
    return(NULL)
  }
  if (!is.null(years) && (!all(range(years) %in% points$year) || mean(years %in% points$year) < minimum_coverage)) {
    return(NULL)
  }
  if (is.null(years)) years <- sort(unique(points$year))
  basis <- splines::ns(points$year, df = df)
  x <- cbind(1, unclass(basis))
  fit <- stats::lm.wfit(x, points$estimate, w = 1 / points$se^2)
  beta <- fit$coefficients
  # Known heteroskedastic errors: the covariance of the weighted least-squares coefficients is (X'WX)^-1.
  v_beta <- solve(crossprod(x * sqrt(1 / points$se^2)))
  x_new <- cbind(1, stats::predict(basis, years))
  v <- x_new %*% v_beta %*% t(x_new)
  curve <- tibble::tibble(year = years, fitted = as.numeric(x_new %*% beta), se = sqrt(diag(v))) |>
    dplyr::mutate(lower = fitted - 1.96 * se, upper = fitted + 1.96 * se)
  structure(curve, vcov = v, df = df)
}
