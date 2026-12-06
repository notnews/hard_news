root <- normalizePath(file.path(testthat::test_path(), "..", ".."))

read_all <- \(f) {
  readr::read_csv(f, col_types = readr::cols(.default = "c"), show_col_types = FALSE, name_repair = "unique_quiet")
}

test_that("the released data carry no direct identifiers", {
  files <- list.files(file.path(root, "data", "raw"), pattern = "\\.csv$", full.names = TRUE)
  for (f in files) {
    cells <- f |>
      read_all() |>
      unlist(use.names = FALSE) |>
      stats::na.omit()
    has <- \(pattern) any(stringr::str_detect(cells, pattern))
    expect_false(has("(?<![\\d.])(?:\\d{1,3}\\.){3}\\d{1,3}(?![\\d.])"), label = paste(basename(f), "IP address"))
    expect_false(has("[\\w.+-]+@[\\w-]+\\.[A-Za-z]{2,}"), label = paste(basename(f), "email"))
  }
})

# Platform contributor IDs stay in the raw files; nothing generated repeats them.
test_that("no Figure Eight contributor ID appears in the generated tables or documentation", {
  ids <- read_all(file.path(root, "data", "raw", "figure_eight_judgments.csv"))[["_worker_id"]] |> unique()
  dirs <- c(file.path(root, "tabs"), file.path(root, "docs"))
  generated <- list.files(dirs, pattern = "\\.(csv|tex)$", full.names = TRUE)
  for (f in generated) {
    text <- paste(readLines(f, warn = FALSE), collapse = " ")
    expect_false(any(stringr::str_detect(text, paste0("\\b", ids[1:50], "\\b"))), label = basename(f))
  }
})
