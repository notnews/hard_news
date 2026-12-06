raw_path <- \(name) file.path(raw_dir, name)

verify_sources <- function() {
  found <- purrr::map_chr(names(raw_files), \(f) digest::digest(file = raw_path(f), algo = "sha256"))
  bad <- names(raw_files)[found != raw_files]
  if (length(bad) > 0) stop("Hash mismatch: ", paste(bad, collapse = ", "))
  invisible(TRUE)
}

# The archive extracts are written by R/01_extract_archive.R together with their hashes.
check_extract_hashes <- function() {
  lines <- readLines(raw_path(extract_hash_file))
  parts <- stringr::str_split_fixed(lines, "  ", 2)
  found <- purrr::map_chr(parts[, 2], \(f) digest::digest(file = raw_path(f), algo = "sha256"))
  bad <- parts[found != parts[, 1], 2]
  if (length(bad) > 0) stop("Extract hash mismatch: ", paste(bad, collapse = ", "))
  invisible(TRUE)
}

read_strict_csv <- function(path) {
  data <- readr::read_csv(path, col_types = readr::cols(.default = "c"), na = c("", "NA"))
  if (nrow(readr::problems(data)) > 0) stop("Parsing problems in ", path)
  data
}

# One row per sampled segment. broadcast_time is the archive duration field the 2020 sampler weighted by.
read_segments <- function(dir = raw_dir) {
  read_strict_csv(file.path(dir, "sample_segments.csv")) |>
    dplyr::transmute(
      sample_id,
      year = as.integer(year), date, program_title, channel,
      special = special == "TRUE", abstract = broadcast_abstract,
      weight = as.numeric(broadcast_time), broadcasts_in_year = as.integer(broadcasts_in_year),
      news_committed = news_majority, geography_committed = geography_majority
    ) |>
    assertr::assert(assertr::is_uniq, sample_id) |>
    assertr::verify(length(sample_id) == (last_year - first_year + 1) * sample_per_year) |>
    assertr::assert(assertr::in_set(c("ABC", "CBS", "NBC", "CNN", "FNC", "PBS", "MSNBC")), channel) |>
    assertr::verify(all(weight > 0))
}

news_question <- "does_the_news_deal_with_a_concern_or_event_that_is_politically_consequential_or_not"
geography_question <- "does_the_news_deal_with_a_local_national_or_international_concern_or_event"

read_figure_eight <- \(dir = raw_dir) read_strict_csv(file.path(dir, "figure_eight_judgments.csv"))

# Three work judgments per sampled segment, in the order the sample file lists its coders. Workers get a dense
# index so that no platform contributor ID leaves the raw data.
read_judgments <- function(dir = raw_dir) {
  read_figure_eight(dir) |>
    dplyr::filter(tolower(`_golden`) == "false") |>
    dplyr::transmute(
      sample_id = id, worker_id = `_worker_id`,
      news = sub("_news$", "", .data[[news_question]]), geography = .data[[geography_question]]
    ) |>
    dplyr::mutate(coder = dplyr::dense_rank(worker_id)) |>
    dplyr::group_by(sample_id) |>
    dplyr::mutate(position = dplyr::row_number()) |>
    dplyr::ungroup() |>
    assertr::assert(assertr::in_set(news_levels), news) |>
    assertr::assert(assertr::in_set(geography_levels), geography) |>
    assertr::verify(all(table(sample_id) == 3))
}

# Gold items accept one or more labels, separated by newlines in the platform export.
split_gold <- function(x) {
  stringr::str_split(stringr::str_replace_all(x, "\r", ""), "\n") |> purrr::map(\(v) trimws(v[v != ""]))
}

read_gold_judgments <- function(dir = raw_dir) {
  read_figure_eight(dir) |>
    dplyr::filter(tolower(`_golden`) == "true") |>
    dplyr::transmute(
      gold_id = id, worker_id = `_worker_id`,
      news = .data[[news_question]], geography = .data[[geography_question]],
      news_gold_raw = .data[[paste0(news_question, "_gold")]],
      geography_gold_raw = .data[[paste0(geography_question, "_gold")]],
      news_gold = split_gold(news_gold_raw), geography_gold = split_gold(geography_gold_raw)
    )
}

read_gold_items <- \(dir = raw_dir) read_strict_csv(file.path(dir, "gold_items.csv"))

read_extract <- \(name, dir = raw_dir) readr::read_csv(file.path(dir, name), show_col_types = FALSE)
read_archive_totals <- \(dir = raw_dir) read_extract("archive_year_totals.csv", dir)
read_archive_channel_year <- \(dir = raw_dir) read_extract("archive_channel_year.csv", dir)
read_archive_matches <- function(dir = raw_dir) {
  read_extract("archive_matches.csv", dir) |> dplyr::mutate(sample_id = as.character(sample_id))
}

# LLM codes for the archive frame, written by llm/annotate.py. Absent rows (years not yet coded) read as NA.
read_llm_labels <- function(dir = raw_dir) {
  path <- file.path(dir, "llm_labels.csv.gz")
  if (!file.exists(path)) {
    return(tibble::tibble(
      archive_row = integer(), sample_id = character(), year = integer(), news_llm = character(),
      geography_llm = character(), llm_status = character()
    ))
  }
  readr::read_csv(path, col_types = readr::cols(.default = "c"), na = c("", "NA")) |>
    dplyr::transmute(
      archive_row = as.integer(archive_row), sample_id, year = as.integer(year),
      news_llm = news, geography_llm = geography, llm_status = status
    )
}

# The frame rows the LLM can label, with the durations the archive extract resolved for them.
read_frame <- function(path = file.path(derived_dir, "frame_texts.csv.gz")) {
  readr::read_csv(path, col_types = readr::cols(.default = "c"), na = c("", "NA")) |>
    dplyr::transmute(
      archive_row = as.integer(archive_row), year = as.integer(year), channel, special = special == "TRUE",
      sample_id, weight = as.numeric(weight), duration = as.numeric(duration), duration_source, text_kind
    )
}

# The LLM's codes for the sampled segments from the evidence-bearing run (llm/annotate.py sample).
read_llm_sample <- function(dir = raw_dir) {
  read_strict_csv(file.path(dir, "llm_sample_codes.csv")) |>
    dplyr::transmute(sample_id, news = news, geography = geography, llm_status = status)
}
