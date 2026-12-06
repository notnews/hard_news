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

test_that("a label needs two of three coders and a not-clear majority leaves the segment unlabelled", {
  expect_equal(majority_label("hard", "hard", "soft"), "hard")
  expect_equal(majority_label("soft", "hard", "soft"), "soft")
  expect_equal(majority_label("hard", "soft", "not_clear"), NA_character_)
  expect_equal(majority_label("not_clear", "not_clear", "hard"), NA_character_)
  expect_equal(majority_label("local", "national", "international"), NA_character_)
  expect_equal(majority_label(c("a", "b"), c("a", "b"), c("a", "c")), c("a", "b"))
})

test_that("a unanimous label needs all three coders", {
  expect_equal(unanimous_label("hard", "hard", "hard"), "hard")
  expect_equal(unanimous_label("hard", "hard", "soft"), NA_character_)
  expect_equal(unanimous_label("not_clear", "not_clear", "not_clear"), NA_character_)
})

test_that("gold keys with several accepted labels are split and any accepted label counts", {
  expect_equal(split_gold("national\nnot_clear"), list(c("national", "not_clear")))
  expect_equal(split_gold("hard_news"), list("hard_news"))
  accepted <- split_gold(c("national\ninternational", "soft_news"))
  expect_equal(gold_correct(c("international", "soft_news"), accepted), c(TRUE, TRUE))
  expect_equal(gold_correct(c("local", "hard_news"), accepted), c(FALSE, FALSE))
})

test_that("the earlier draft's rule scored correct soft-news answers as wrong", {
  expect_false(gold_correct_old_rule("soft_news", "soft_news", "news"))
  expect_true(gold_correct_old_rule("hard_news", "hard_news", "news"))
  expect_false(gold_correct_old_rule("national", "national\ninternational", "geography"))
})
