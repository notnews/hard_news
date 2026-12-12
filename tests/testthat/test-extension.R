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


# A sampled period with known truth fixes the model's error rates; a later archive year with a different true
# share, coded with the same error rates, is corrected back to that share.
test_that("calibrated shares recover a planted share from the model's error rates", {
  set.seed(4)
  n <- 4000
  segments <- tibble::tibble(
    sample_id = as.character(seq_len(n)), year = rep(2001:2010, each = n / 10), domain = TRUE,
    p_soft = rbinom(n, 1, 0.15), w_airtime = rexp(n, 1 / 100) + 1
  ) |>
    dplyr::mutate(f = ifelse(p_soft == 1, rbinom(n, 1, 0.75), rbinom(n, 1, 0.05)))
  frame_n <- 20000
  truth <- 0.4
  frame <- tibble::tibble(
    archive_row = seq_len(frame_n), year = 2020L, channel = "ABC", special = FALSE,
    duration = rexp(frame_n, 1 / 120) + 5, true_soft = rbinom(frame_n, 1, truth)
  ) |>
    dplyr::mutate(f = ifelse(true_soft == 1, rbinom(frame_n, 1, 0.75), rbinom(frame_n, 1, 0.05)))
  labels <- dplyr::bind_rows(
    tibble::tibble(archive_row = NA_integer_, sample_id = segments$sample_id, f = segments$f),
    tibble::tibble(archive_row = frame$archive_row, sample_id = NA_character_, f = frame$f)
  ) |>
    dplyr::transmute(archive_row, sample_id, news_llm = ifelse(f == 1, "soft", "hard"), geography_llm = "national")
  cal <- calibration(segments, labels, "soft", 2001:2010, replicates = 100)
  expect_equal(unname(cal$point), c(0.75, 0.05), tolerance = 0.05)
  shares <- model_shares(frame, labels |> dplyr::filter(!is.na(archive_row)), "soft")
  fixed <- corrected_shares(shares, cal)
  true_share <- sum(frame$duration * frame$true_soft) / sum(frame$duration)
  expect_lt(abs(fixed$estimate - true_share), 3 * fixed$se)
  expect_gt(abs(shares$q - true_share), 3 * fixed$se)
})
