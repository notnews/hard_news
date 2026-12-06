root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
old_wd <- setwd(root)
withr::defer(setwd(old_wd), testthat::teardown_env())
source("scripts/00_config.R", local = TRUE)
modules <- c(
  "sources.R", "durations.R", "coding.R", "reliability.R", "measurement.R", "analysis.R", "definitions.R",
  "extension.R", "paper.R"
)
for (module in modules) {
  source(project_file("R", module), local = TRUE)
}

# Votes from three coders who share one confusion matrix, plus a gold rater on a fifth of the items.
simulate_votes <- function(n = 3000, prevalence = c(hard = 0.75, soft = 0.2, not_clear = 0.05), seed = 1) {
  set.seed(seed)
  levels <- names(prevalence)
  confusion <- rbind(c(0.92, 0.06, 0.02), c(0.25, 0.70, 0.05), c(0.30, 0.30, 0.40))
  truth <- sample(levels, n, replace = TRUE, prob = prevalence)
  votes <- purrr::map(1:3, \(p) {
    tibble::tibble(
      sample_id = as.character(seq_len(n)), position = p, coder = sample(1:200, n, replace = TRUE),
      news = vapply(truth, \(t) sample(levels, 1, prob = confusion[match(t, levels), ]), character(1))
    )
  }) |> purrr::list_rbind()
  gold <- tibble::tibble(sample_id = as.character(seq_len(n %/% 5)), news = truth[seq_len(n %/% 5)])
  list(votes = votes, gold = gold, truth = truth, confusion = confusion, prevalence = prevalence)
}

test_that("the shared-confusion model recovers the planted confusion matrix and prevalence", {
  sim <- simulate_votes()
  long <- ratings_long(sim$votes, "news", gold = sim$gold)
  fit <- fit_dawid_skene(long)
  post <- class_posteriors(fit)
  expect_equal(nrow(post), 3000)
  expect_equal(rowSums(as.matrix(post[, -1])), rep(1, 3000), tolerance = 1e-6)
  recovered <- confusion_table(fit, long) |>
    dplyr::filter(rater == "human") |>
    tidyr::pivot_wider(names_from = answer, values_from = probability)
  expect_equal(
    as.matrix(recovered[, c("hard", "soft", "not_clear")]), unname(sim$confusion),
    tolerance = 0.05, ignore_attr = TRUE
  )
  expect_equal(
    colMeans(as.matrix(post[, c("p_hard", "p_soft", "p_not_clear")])), unname(sim$prevalence),
    tolerance = 0.03, ignore_attr = TRUE
  )
  modal <- class_levels$news[max.col(as.matrix(post[, -1]))]
  truth <- sim$truth[as.integer(post$sample_id)]
  expect_gt(mean(modal == truth), 0.9)
})

test_that("the gold rater is anchored to the identity and dominates the posterior where it rates", {
  sim <- simulate_votes()
  long <- ratings_long(sim$votes, "news", gold = sim$gold)
  fit <- fit_dawid_skene(long)
  gold_matrix <- confusion_table(fit, long) |>
    dplyr::filter(rater == "gold") |>
    tidyr::pivot_wider(names_from = answer, values_from = probability)
  expect_true(all(diag(as.matrix(gold_matrix[, c("hard", "soft", "not_clear")])) > 0.99))
  post <- class_posteriors(fit) |> dplyr::inner_join(sim$gold, by = "sample_id")
  p_truth <- vapply(seq_len(nrow(post)), \(i) post[[paste0("p_", post$news[i])]][i], numeric(1))
  expect_gt(min(p_truth), 0.95)
})

test_that("an LLM rater gets its own confusion matrix", {
  sim <- simulate_votes(n = 1500)
  llm <- tibble::tibble(
    sample_id = as.character(seq_len(1500)),
    news = ifelse(runif(1500) < 0.9, sim$truth, sample(class_levels$news, 1500, replace = TRUE))
  )
  long <- ratings_long(sim$votes, "news", llm = llm)
  expect_setequal(attr(long, "raters"), c("human", "llm"))
  fit <- fit_dawid_skene(long)
  llm_matrix <- confusion_table(fit, long) |>
    dplyr::filter(rater == "llm") |>
    tidyr::pivot_wider(names_from = answer, values_from = probability)
  expect_true(all(diag(as.matrix(llm_matrix[, c("hard", "soft", "not_clear")])) > 0.8))
})

test_that("per-coder pooling keeps one rater per coder", {
  sim <- simulate_votes(n = 600)
  long <- ratings_long(sim$votes, "news", pooling = "per_coder")
  expect_equal(length(attr(long, "raters")), dplyr::n_distinct(sim$votes$coder))
})

test_that("on the real votes, shared pooling predicts the held-out gold keys best", {
  prepared <- readRDS(prepared_data_file)
  gold <- gold_single_labels(prepared$gold_items, prepared$judgments)
  comparison <- compare_measurement_models(prepared$judgments, gold, "news", prepared$segments)
  best <- comparison$model[which.min(comparison$log_loss)]
  expect_equal(best, "dawid_skene_shared")
  shared <- comparison$log_loss[comparison$model == "dawid_skene_shared"]
  expect_lt(shared, comparison$log_loss[comparison$model == "majority"] / 2)
})

# A frame with a known outcome, an 85%-accurate prediction on every row, and a 100-per-year sample drawn with
# probability proportional to a random weight: the prediction-powered estimate recovers the frame mean.
simulate_ppi <- function(seed = 2) {
  set.seed(seed)
  years <- 2001:2010
  frame <- purrr::map(years, \(y) {
    n <- 2000
    truth <- rbinom(n, 1, 0.1 + (y - 2001) / 50)
    tibble::tibble(
      archive_row = (y - 2001) * n + seq_len(n), year = y, channel = "ABC", special = FALSE,
      duration = rexp(n, 1 / 120) + 10, weight = rexp(n, 1 / 150) + 10, truth,
      f_soft = ifelse(runif(n) < 0.85, truth, 1 - truth)
    )
  }) |> purrr::list_rbind()
  sampled <- frame |>
    dplyr::group_by(year) |>
    dplyr::mutate(theta = successive_theta(weight, 100), pi = inclusion_probability(weight, theta)) |>
    dplyr::slice_sample(n = 100, weight_by = weight) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      sample_id = as.character(archive_row), p_soft = truth, domain = TRUE,
      w_segment = 1 / pi, w_airtime = duration / pi
    )
  list(frame = frame, sampled = sampled)
}

# Over several draws the errors centre on zero and the standard errors are of the right size (|z| averages
# 0.8 for a correct normal interval; the airtime version runs somewhat above that because duration times the
# inverse probability is heavy-tailed at 100 draws per year).
test_that("the prediction-powered share recovers the frame's true share with a usable standard error", {
  runs <- purrr::map(1:5, \(seed) {
    sim <- simulate_ppi(seed)
    truth <- sim$frame |>
      dplyr::group_by(year) |>
      dplyr::summarise(segment = mean(truth), airtime = sum(duration * truth) / sum(duration))
    seg <- ppi_shares(sim$frame, sim$sampled, "p_soft", "f_soft", "segment")
    air <- ppi_shares(sim$frame, sim$sampled, "p_soft", "f_soft", "airtime")
    naive <- sim$frame |>
      dplyr::group_by(year) |>
      dplyr::summarise(f = mean(f_soft))
    expect_equal(nrow(seg), 10)
    tibble::tibble(
      seg_err = seg$estimate - truth$segment, seg_z = (seg$estimate - truth$segment) / seg$se,
      air_err = air$estimate - truth$airtime, air_z = (air$estimate - truth$airtime) / air$se,
      naive_err = naive$f - truth$segment
    )
  }) |>
    purrr::list_rbind()
  expect_lt(abs(mean(runs$seg_err)), 0.01)
  expect_lt(abs(mean(runs$air_err)), 0.01)
  expect_lt(mean(abs(runs$seg_z)), 1.2)
  expect_lt(mean(abs(runs$air_z)), 1.4)
  expect_lt(mean(abs(runs$seg_err)), mean(abs(runs$naive_err)))
})

test_that("years the archive run has not covered are left out", {
  sim <- simulate_ppi()
  frame <- sim$frame |> dplyr::mutate(f_soft = ifelse(year >= 2009, NA, f_soft))
  out <- ppi_shares(frame, sim$sampled, "p_soft", "f_soft", "segment")
  expect_equal(sort(out$year), 2001:2008)
})

# Egami et al.'s design-based supervised learning estimator with the same inputs: a second route to the same
# yearly shares of segments.
test_that("the hand-rolled estimator agrees with the dsl package", {
  testthat::skip_if_not_installed("dsl")
  sim <- simulate_ppi(3)
  frame <- sim$frame |>
    dplyr::left_join(dplyr::select(sim$sampled, archive_row, p_soft, pi), by = "archive_row") |>
    dplyr::mutate(sample_prob = ifelse(is.na(p_soft), 0.05, pi))
  fit <- dsl::dsl(
    model = "lm", formula = p_soft ~ as.factor(year) - 1, predicted_var = "p_soft", prediction = "f_soft",
    data = as.data.frame(frame), sample_prob = "sample_prob", seed = 1
  )
  ours <- ppi_shares(sim$frame, sim$sampled, "p_soft", "f_soft", "segment")
  # dsl cross-fits a calibration of the prediction before correcting it, so the two point estimates differ by
  # sampling noise, not systematically.
  z <- (unname(fit$coefficients) - ours$estimate) / ours$se
  expect_lt(max(abs(z)), 3)
  expect_lt(abs(mean(z)), 1)
  expect_equal(unname(fit$standard_errors), ours$se, tolerance = 0.5)
})

test_that("a curve through yearly population estimates recovers a planted curve", {
  set.seed(4)
  years <- 1969:2014
  truth <- 0.08 + 0.2 * ((years - 1969) / 45)^2
  se <- rep(0.02, length(years))
  points <- tibble::tibble(year = years, estimate = truth + stats::rnorm(length(years), 0, se), se = se)
  curve <- fit_curve_points(points, spline_df, years)
  expect_equal(nrow(curve), length(years))
  expect_lt(max(abs(curve$fitted - truth)), 0.02)
  expect_true(all(curve$se > 0 & curve$se < 0.02))
  expect_null(fit_curve_points(points[1:5, ], spline_df, years))
  # Points that stop short of the span, as when a year's codes are too incomplete, give no curve to extrapolate.
  expect_null(fit_curve_points(dplyr::filter(points, year <= 2004), spline_df, years))
  expect_null(fit_curve_points(dplyr::filter(points, year %% 4 != 0), spline_df, years))
})

test_that("a blank model code predicts the category's absence, and an uncoded row stays missing", {
  labels <- tibble::tibble(
    archive_row = 1:3, sample_id = NA_character_, news_llm = c("soft", NA, "not_clear"),
    geography_llm = c(NA, "local", "not_clear")
  )
  preds <- llm_predictions(labels)
  expect_equal(preds$f_soft, c(1, 0, 0))
  expect_equal(preds$f_local, c(0, 1, 0))
  joined <- dplyr::left_join(tibble::tibble(archive_row = 1:4), preds, by = "archive_row")
  expect_true(is.na(joined$f_soft[4]))
})
