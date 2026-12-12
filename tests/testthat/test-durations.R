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

test_that("clocks parse with and without am/pm and in the sample file's format", {
  expect_equal(parse_clock("12:21:50 am"), 21 * 60 + 50)
  expect_equal(parse_clock("06:21:50 pm"), 18 * 3600 + 21 * 60 + 50)
  expect_equal(parse_clock("12:00:00 pm"), 12 * 3600)
  expect_equal(parse_clock("12H 21M 50S"), 12 * 3600 + 21 * 60 + 50)
  expect_true(is.na(parse_clock("")))
  expect_equal(parse_hms("23:44:50"), 85490)
  expect_equal(parse_hms("00:03:10"), 190)
})

test_that("a printed range yields a duration only when the end follows the start within three hours", {
  r <- split_range(c(
    "06:21:50 pm-06:22:40 pm", "12:21:50 am-12:06:40 am", "06:21:50 pm-06:21:50 pm", "01:00:00 pm-05:00:00 pm", NA
  ))
  d <- recompute_duration(r$start, r$end)
  expect_equal(d$duration, c(50, NA, NA, NA, NA))
  expect_equal(d$status, c("consistent", "end_before_start", "zero_length", "over_max", "no_times"))
})

test_that("the archive's duration field is classified against the printed range", {
  expect_equal(
    classify_duration(
      c(50, 43250, 85490, 83330, 3720, 390), c(50, 50, NA, 170, NA, 3630),
      c("consistent", "consistent", "end_before_start", "consistent", "no_times", "consistent")
    ),
    c("exact", "plus_12h", "wrapped", "offset", "no_times", "other")
  )
})

test_that("a plausible archive field wins, then the printed range, then imputation", {
  r <- resolve_duration(c(170, 43250, 85490, 390, 3720), c(170, 50, NA, 3630, NA))
  expect_equal(r$duration, c(170, 50, NA, 390, 3720))
  expect_equal(r$source, c("archive_field", "printed_range", "imputed", "archive_field", "archive_field"))
})

test_that("imputation uses the group median and falls back to the overall median", {
  expect_equal(impute_duration(c(NA, 10, 20, NA, 5), c("a", "a", "a", "b", "b")), c(15, 10, 20, 5, 5))
  expect_equal(impute_duration(c(NA, 10, 30), c("a", "b", "b")), c(20, 10, 30))
})

test_that("successive-sampling inclusion probabilities sum to the sample size and stay in (0, 1]", {
  w <- c(rep(100, 1000), 86000)
  theta <- successive_theta(w, 100)
  pi <- inclusion_probability(w, theta)
  expect_equal(sum(pi), 100)
  expect_true(all(pi > 0 & pi <= 1))
  expect_gt(pi[1001], 0.999)
})

test_that("the matching key drops the studio and quality notes the 2020 sample removed", {
  expect_equal(match_key("(Studio) Pope Paul fears"), "popepaulfears")
  expect_equal(match_key("(Report introduced) Foo (video dropout throughout this tape) Bar"), "foobar")
})
