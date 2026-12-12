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

# Fleiss (1971), Table 1: 10 subjects, 14 raters, 5 categories. Counts per category per subject.
fleiss_counts <- rbind(
  c(0, 0, 0, 0, 14), c(0, 2, 6, 4, 2), c(0, 0, 3, 5, 6), c(0, 3, 9, 2, 0), c(2, 2, 8, 1, 1),
  c(7, 7, 0, 0, 0), c(3, 2, 6, 3, 0), c(2, 5, 3, 2, 2), c(6, 5, 2, 1, 0), c(0, 2, 2, 3, 7)
)
fleiss_ratings <- t(apply(fleiss_counts, 1, \(r) rep(seq_along(r), r)))

test_that("Fleiss's kappa reproduces the 1971 worked example", {
  expect_equal(round(irr::kappam.fleiss(fleiss_ratings)$value, 3), 0.210)
})

# Krippendorff (2011), "Computing Krippendorff's alpha-reliability", the four-observer nominal example.
krippendorff_units <- rbind(
  c(1, 2, 3, 3, 2, 1, 4, 1, 2, NA, NA, NA),
  c(1, 2, 3, 3, 2, 2, 4, 1, 2, 5, NA, 3),
  c(NA, 3, 3, 3, 2, 3, 4, 2, 2, 5, 1, NA),
  c(1, 2, 3, 3, 2, 4, 4, 1, 2, 5, 1, NA)
)

test_that("Krippendorff's alpha reproduces the published nominal example", {
  expect_equal(round(irr::kripp.alpha(krippendorff_units, method = "nominal")$value, 3), 0.743)
})

test_that("the wrappers take units in rows and agree with hand formulas on a three-coder example", {
  m <- rbind(
    c("hard", "hard", "hard"), c("hard", "hard", "soft"), c("soft", "soft", "soft"),
    c("hard", "soft", "not_clear"), c("soft", "soft", "hard"), c("hard", "hard", "hard")
  )
  expect_equal(pairwise_agreement(m), mean(c(1, 1 / 3, 1, 0, 1 / 3, 1)))
  expect_equal(unanimous_agreement(m), 3 / 6)
  expect_equal(fleiss_kappa(m), irr::kappam.fleiss(m)$value)
  codes <- t(matrix(as.integer(factor(m)), nrow(m)))
  expect_equal(krippendorff_alpha(m), irr::kripp.alpha(codes, method = "nominal")$value)
  expect_false(isTRUE(all.equal(krippendorff_alpha(m), irr::kripp.alpha(t(codes), method = "nominal")$value)))
  perfect <- matrix("hard", 5, 3)
  expect_equal(pairwise_agreement(perfect), 1)
  expect_equal(unanimous_agreement(perfect), 1)
})
