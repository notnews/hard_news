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

fixture_codes <- function() {
  tibble::tibble(
    sample_id = c("a", "b", "c", "d", "e"),
    political_relevance = c(1L, 0L, 1L, 0L, NA),
    societal_focus = c(1L, 0L, 0L, 1L, NA),
    notnews_label = c("hard", "soft", NA, NA, NA),
    notnews_status = c("classified", "classified", "discordant", "discordant", "invalid_response")
  )
}

test_that("the notnews outcomes follow the concordance rule and leave uncoded stories missing", {
  segments <- tibble::tibble(
    sample_id = c("a", "b", "c", "d", "e"), news_llm = c("hard", "soft", "hard", "hard", "soft"),
    p_soft = c(0.1, 0.9, 0.2, 0.3, 0.8)
  )
  o <- definition_outcomes(segments, fixture_codes())
  expect_equal(o$d3_soft, c(0, 1, 0, 0, NA))
  expect_equal(o$d3_hard, c(1, 0, 0, 0, NA))
  expect_equal(o$d3_discordant, c(0, 0, 1, 1, 0))
  expect_equal(o$d2_nonpolitical, c(0, 1, 0, 1, NA))
  expect_equal(o$d4_nosocietal, c(0, 1, 1, 0, NA))
  expect_equal(o$d3_uncoded, c(0, 0, 0, 0, 1))
  expect_equal(o$d1_soft, c(0, 1, 0, 0, 1))
})

test_that("the committed notnews codes obey the rule on every row", {
  codes <- read_llm_sample_notnews()
  expect_equal(nrow(codes), 5200)
  both <- !is.na(codes$political_relevance) & !is.na(codes$societal_focus)
  expect_true(all(codes$notnews_label[both & codes$political_relevance == 1 & codes$societal_focus == 1] == "hard"))
  expect_true(all(codes$notnews_label[both & codes$political_relevance == 0 & codes$societal_focus == 0] == "soft"))
  expect_true(all(is.na(codes$notnews_label[both & codes$political_relevance != codes$societal_focus])))
  expect_true(all(codes$notnews_status[both & codes$political_relevance != codes$societal_focus] == "discordant"))
  expect_true(all(is.na(codes$notnews_label[!both])))
})

test_that("definition curves are proportions and the 2020 model-code curve matches the direct estimate", {
  defs <- readRDS(definitions_file)
  a <- defs$anchors
  levels_only <- a$estimate[!stringr::str_starts(a$quantity, "change") & a$quantity != "per_decade"]
  expect_true(all(levels_only >= 0 & levels_only <= 1))
  c <- defs$curves
  expect_setequal(unique(c$definition), names(definition_labels))
  est <- readRDS(estimates_file)
  keep <- est$anchors$estimand == "airtime" & est$anchors$method == "posterior" &
    est$anchors$span == "stable" & est$anchors$df == spline_df & est$anchors$outcome == "soft"
  main <- est$anchors[keep, ]
  paper <- a[a$definition == "d1_posterior", ]
  expect_equal(paper$estimate[match(main$quantity, paper$quantity)], main$estimate, tolerance = 1e-8)
  # Among coded abstracts the rubric's three classes partition the airtime; one-axis and uncoded are shares of all.
  last <- as.character(max(c$year))
  pick <- \(d) a$estimate[a$definition == d & a$quantity == last]
  expect_lt(pick("d3_discordant") + pick("d3_uncoded"), 1)
})
