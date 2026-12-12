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
prepared <- readRDS(prepared_data_file)
est <- readRDS(estimates_file)
segments <- prepared$segments
domain <- segments[segments$domain, ]
macros <- unlist(lapply(
  c("macros.tex", "macros_definitions.tex", "macros_extension.tex", "macros_captions.tex"),
  \(f) readLines(file.path(table_dir, f))
))

test_that("the raw files have the documented sizes", {
  expect_equal(nrow(segments), 5200)
  expect_equal(nrow(prepared$judgments), 15600)
  expect_true(all(table(prepared$judgments$sample_id) == 3))
  expect_equal(nrow(prepared$gold), 14411)
  expect_equal(dplyr::n_distinct(prepared$gold$gold_id), 237)
  expect_equal(nrow(prepared$gold_items), 237)
  expect_equal(as.integer(table(segments$year)), rep(100L, 52))
})

test_that("the coder columns in the sample file are the judgments file in order", {
  raw <- read_strict_csv(raw_path("sample_segments.csv"))
  long <- prepared$judgments |>
    dplyr::select(sample_id, position, news) |>
    tidyr::pivot_wider(names_from = position, values_from = news, names_prefix = "news_coder_")
  joined <- dplyr::inner_join(raw, long, by = "sample_id", suffix = c("", ".rebuilt"))
  expect_equal(joined$news_coder_1, joined$news_coder_1.rebuilt)
  expect_equal(joined$news_coder_3, joined$news_coder_3.rebuilt)
})

test_that("the majority rule reproduces the 2020 labels except the not-clear majorities", {
  same <- \(a, b) sum(dplyr::coalesce(a == b, is.na(a) & is.na(b)))
  expect_equal(same(segments$news, segments$news_committed), 5200)
  expect_equal(same(segments$geography, segments$geography_committed), 5184)
  same_label <- dplyr::coalesce(segments$geography == segments$geography_committed, FALSE)
  differ <- segments[!same_label & !is.na(segments$geography_committed), ]
  expect_true(all(differ$geography_committed == "not_clear"))
})

test_that("the network evening-news domain and its unlabelled counts match the earlier draft", {
  expect_equal(nrow(domain), 3928)
  expect_equal(as.integer(table(domain$channel)[c("ABC", "CBS", "NBC")]), c(1374L, 1228L, 1326L))
  expect_equal(sum(is.na(domain$news)), 10)
  expect_equal(sum(is.na(domain$geography)), 204)
  expect_equal(sum(is.na(domain$geography_committed)), 195)
})

test_that("gold accuracy is 95 and 92 percent, and the earlier rule gives the 88 percent figures it reported", {
  g <- gold_accuracy(prepared$gold)
  pick <- \(v, r) g$accuracy[g$variable == v & g$rule == r]
  expect_equal(round(pick("news", "any_accepted"), 3), 0.952)
  expect_equal(round(pick("geography", "any_accepted"), 3), 0.921)
  expect_equal(round(pick("news", "earlier_draft"), 3), 0.881)
  expect_equal(round(pick("geography", "earlier_draft"), 3), 0.886)
})

test_that("the reliability figures the earlier draft printed are Fleiss's kappa, now labelled as such", {
  r <- reliability_table(prepared$judgments)
  pick <- \(v, m) r$value[r$variable == v & r$sample == "all" & r$measure == m]
  expect_equal(round(pick("geography", "fleiss_kappa"), 2), 0.38)
  expect_equal(round(pick("news", "fleiss_kappa"), 2), 0.29)
  expect_equal(round(pick("news", "unanimous"), 3), 0.794)
})

test_that("every sampled segment's weight is the archive's duration field and the frame matches the sample's counts", {
  expect_true(all(prepared$matches$match_kind == "matched"))
  weight <- segments$weight[match(prepared$matches$sample_id, segments$sample_id)]
  expect_true(all(prepared$matches$archive_duration == weight))
  sampled <- prepared$totals[!is.na(prepared$totals$broadcasts_in_year_reported), ]
  expect_equal(range(sampled$year), c(1968, 2019))
  gap <- sampled$n_frame - sampled$broadcasts_in_year_reported
  expect_true(all(abs(gap) / sampled$n_frame < 0.03))
})

test_that("inclusion probabilities are a design: in (0, 1], summing to 100 per year, with the population recovered", {
  expect_true(all(segments$pi > 0 & segments$pi <= 1))
  expect_equal(segments$pi, segments$pi_extract, tolerance = 1e-8)
  ht <- segments |>
    dplyr::group_by(year) |>
    dplyr::summarise(ratio = sum(1 / pi) / dplyr::first(n_frame))
  expect_true(all(ht$ratio > 0.7 & ht$ratio < 1.3))
  check <- prepared$pi_check
  expect_true(all(abs(check$pi_formula - check$pi_monte_carlo) < 0.002))
  frame_pi <- prepared$frame |>
    dplyr::inner_join(dplyr::filter(prepared$totals, !is.na(broadcasts_in_year_reported)), by = "year") |>
    dplyr::mutate(pi = inclusion_probability(weight, theta))
  expect_equal(unname(as.numeric(tapply(frame_pi$pi, frame_pi$year, sum))), rep(100, 52), tolerance = 1e-6)
})

test_that("durations are positive and the corrupted archive values never enter the analysis weights", {
  expect_true(all(segments$duration > 0 & segments$duration <= max_duration))
  expect_equal(sum(segments$duration_class == "wrapped"), 331)
  expect_true(all(segments$duration_source[segments$duration_class == "wrapped"] == "imputed"))
  expect_true(all(segments$w_airtime > 0))
})

test_that("period shares are proportions with ordered intervals and the sample sizes add up", {
  s <- est$shares
  expect_true(all(s$estimate >= 0 & s$estimate <= 1))
  expect_true(all(s$lower <= s$estimate & s$estimate <= s$upper))
  soft <- s[s$by == "period" & s$estimand == "airtime" & s$outcome == "soft" & s$method == "majority", ]
  expect_equal(sum(soft$n), sum(!is.na(domain$news)))
  posterior <- s[s$by == "period" & s$estimand == "airtime" & s$outcome == "soft" & s$method == "posterior", ]
  expect_equal(sum(posterior$n), nrow(domain))
})

test_that("a second route to the airtime share agrees with the survey package", {
  s <- est$shares
  d <- domain[!is.na(domain$soft) & domain$period == "2008--19", ]
  pick <- function(m) {
    s$estimate[s$by == "period" & s$estimand == "airtime" & s$outcome == "soft" & s$group == "2008--19" & s$method == m]
  }
  dp <- domain[domain$period == "2008--19", ]
  expect_equal(pick("posterior"), stats::weighted.mean(dp$p_soft, dp$w_airtime))
  expect_equal(
    pick("majority"),
    stats::weighted.mean(d$soft, d$w_airtime)
  )
})

test_that("the stable coverage span is 1969-2014 and the curves are read off it", {
  expect_equal(stable_span(prepared$channel_year), 1969:2014)
  span <- est$span
  expect_equal(c(span$first, span$last, span$n_years), c(1969, 2014, 46))
  a <- est$anchors
  keep <- a$estimand == "airtime" & a$method == "posterior" & a$span == "stable" & a$df == spline_df &
    a$outcome == "soft"
  main <- a[keep, ]
  expect_setequal(main$quantity, c(
    "1969", "1980", "1990", "2000", "2010", "2014", "change", "per_decade",
    "change_from_1980", "change_from_1990", "change_from_2000", "change_from_2010"
  ))
  pick <- \(q) main$estimate[main$quantity == q]
  expect_equal(pick("change_from_2000"), pick("2014") - pick("2000"))
  expect_equal(pick("change"), pick("2014") - pick("1969"))
  expect_equal(pick("per_decade"), pick("change") / 4.5)
  expect_true(all(main$se > 0))
  levels_only <- a$estimate[!stringr::str_starts(a$quantity, "change") & a$quantity != "per_decade"]
  expect_true(all(levels_only > 0 & levels_only < 1))
})

test_that("the fitted curve is the design-weighted spline regression and the local smoother agrees with it", {
  design <- subset(news_design(domain, "airtime"), year %in% 1969:2014)
  curve <- fit_curve(design, "p_soft", years = 1969:2014)
  d <- subset(design, !is.na(design$variables$p_soft))
  basis <- splines::ns(d$variables$year, df = spline_df)
  d$variables[paste0("b", 1:spline_df)] <- as.data.frame(unclass(basis))
  fit <- survey::svyglm(p_soft ~ b1 + b2 + b3 + b4, design = d)
  expect_equal(curve$fitted, as.numeric(cbind(1, predict(basis, 1969:2014)) %*% coef(fit)), tolerance = 1e-8)
  linear <- fit_curve(design, "p_soft", df = 1, years = c(1969, 2014))
  slope <- survey::svyglm(p_soft ~ year, design = d)
  expect_equal(diff(linear$fitted), unname(coef(slope)[["year"]] * 45), tolerance = 1e-6)
  local <- est$anchors_local
  a <- est$anchors
  for (o in c("soft", "local")) {
    keep <- a$estimand == "airtime" & a$method == "posterior" & a$span == "stable" & a$df == spline_df &
      a$outcome == o & !stringr::str_starts(a$quantity, "change") & a$quantity != "per_decade"
    spline <- a[keep, ]
    lo <- local[local$outcome == o, ]
    z <- (lo$fitted[match(spline$quantity, lo$year)] - spline$estimate) / spline$se
    expect_lt(max(abs(z)), 2.5)
  }
})

test_that("balancing the channels gives each network one third of every year's weight", {
  balanced <- balance_channels(news_design(domain, "airtime"))
  totals <- balanced$variables |>
    dplyr::mutate(w = weights(balanced)) |>
    dplyr::filter(w > 0) |>
    dplyr::group_by(year, channel) |>
    dplyr::summarise(t = sum(w), .groups = "drop") |>
    dplyr::group_by(year) |>
    dplyr::summarise(spread = max(t) / min(t), k = dplyr::n(), .groups = "drop")
  expect_true(all(totals$k == 3))
  expect_equal(totals$spread, rep(1, nrow(totals)), tolerance = 1e-8)
})

# The manuscript compiles with -halt-on-error, which catches a macro it uses but the pipeline did not write;
# this test catches the reverse, a macro the pipeline writes that the manuscript no longer uses.
test_that("every generated macro is used in the manuscript and none is defined twice", {
  defined <- stringr::str_match(macros, "\\\\newcommand\\{\\\\([A-Za-z]+)\\}")[, 2]
  defined <- defined[!is.na(defined)]
  expect_equal(anyDuplicated(defined), 0L)
  parts <- file.path(project_root, "ms", c("main.tex", "supplement.tex"))
  tex <- paste(unlist(lapply(parts, readLines)), collapse = "\n")
  unused <- defined[!stringr::str_detect(tex, paste0("\\\\", defined, "(?![A-Za-z])"))]
  # Fitted values at every anchor year are generated for all four outcomes so that the prose can quote any of
  # them; the ones the text does not use are in the anchor tables.
  anchor_family <- stringr::str_detect(unused, "^(soft|local|national|international)Y[A-F](Lo|Hi|Archive)?$")
  expect_equal(unused[!anchor_family], character(0))
})

test_that("the measurement model's posteriors predict the held-out gold keys better than majority labels", {
  m <- est$measurement_models
  for (v in c("news", "geography")) {
    shared <- m$log_loss[m$variable == v & m$model == "dawid_skene_shared"]
    expect_lt(shared, m$log_loss[m$variable == v & m$model == "majority"])
  }
  g <- est$llm_gold
  expect_true(all(g$accuracy > 0.9))
  posteriors <- domain[, c("p_hard", "p_soft", "p_not_clear_news")]
  expect_equal(unname(rowSums(posteriors)), rep(1, nrow(domain)), tolerance = 1e-6)
})
