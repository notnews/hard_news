# Writes the small archive extracts behind the sampling weights and the archive description.
#
# Usage:
#   Rscript --no-init-file R/01_extract_archive.R data/archive/vandy.csv [data/archive/vandy_2020_2025.jsonl]
#
# vandy.csv is the historical Vanderbilt Television News Archive export (1968-2019) documented at
# https://github.com/notnews/vandy_tv_news_abstracts and deposited at https://doi.org/10.7910/DVN/BP2JXU
# (file 3654192, 431.8 MB, MD5 4399295784be824e5c59914a4c0bf343). The file is access-restricted on Dataverse;
# the dataset owners download it with
#   curl -L -H "X-Dataverse-key: $DATAVERSE_API_TOKEN" -o data/archive/vandy.csv \
#     https://dataverse.harvard.edu/api/access/datafile/3654192
# The optional second file is the archive's 2020-2025 extension from the same deposit (vandy_2020_2025_data.tar.gz,
# file 13898978, 35.9 MB; the JSON lines inside have the historical columns), which carries no sample and serves
# only as the population the language model codes. data/archive/ is git-ignored. The public pipeline and the
# tests use only the files this script writes.
#
# What it does:
# 1. Rebuilds the 2020 sampling frame (segments with an abstract longer than 50 characters, a positive archive
#    duration, and no boilerplate notes) and compares its size per year with broadcasts_in_year in the sample.
# 2. Computes each year's successive-sampling parameter theta from the archive duration field the sampler used.
# 3. Recomputes durations from the printed clock ranges and classifies the archive's duration field.
# 4. Matches the 5,200 sampled segments to archive rows within their program and day by abstract similarity.
# 5. Checks the inclusion-probability formula against a Monte Carlo of the sampler for two years.

args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 1:2) stop("Usage: R/01_extract_archive.R <vandy.csv> [vandy_2020_2025.jsonl]")
archive_path <- args[[1]]
extension_path <- if (length(args) == 2) args[[2]] else NULL
archive_md5 <- "4399295784be824e5c59914a4c0bf343"
extension_md5 <- "d2d08870e9b52b1007727b4147b39880"
source("R/durations.R")
out_dir <- file.path("data", "raw")
derived_dir <- file.path("data", "derived")
dir.create(derived_dir, recursive = TRUE, showWarnings = FALSE)
set.seed(20201001)

found <- digest::digest(file = archive_path, algo = "md5")
if (found != archive_md5) stop("vandy.csv MD5 ", found, " does not match ", archive_md5)
if (!is.null(extension_path)) {
  found <- digest::digest(file = extension_path, algo = "md5")
  if (found != extension_md5) stop("extension MD5 ", found, " does not match ", extension_md5)
}

sample_per_year <- 100
networks <- c("ABC", "CBS", "NBC")
boilerplate <- c(
  "part of the Vanderbilt Television News Archive collection", "The following file names represent",
  "Note to sponsor members", "For additional details contact the Archive"
)

message("Reading ", archive_path)
archive <- readr::read_csv(
  archive_path,
  col_types = readr::cols(.default = readr::col_character()), lazy = FALSE, progress = FALSE
)
if (!is.null(extension_path)) {
  message("Reading ", extension_path)
  extension <- jsonlite::stream_in(file(extension_path), verbose = FALSE) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    dplyr::select(-year)
  archive <- dplyr::bind_rows(archive, extension[names(archive)])
}
# The 2020-2025 extension carries commercials, previews and sign-offs as their own rows; those leave the frame.
# The historical index has stories titled "Commercial Airliner ..." and sampled rows titled "Good Night", so only
# extension rows are screened, which leaves the historical frame as the 2020 sampler drew it. From 2020 parts of
# the index are transcript segments rather than indexer abstracts (CBS and NBC from 2020, every channel from
# 2024); a channel-year is marked "transcript" when fewer than half of its rows open with the indexer's
# "(Studio: ...)" convention. The coding scheme was validated on abstracts, so the kind is kept beside every row.
advertising <- "^(commercial|good night|preview and introduction|promo)"
archive <- archive |>
  dplyr::mutate(
    row = dplyr::row_number(),
    abstract = stringr::str_squish(dplyr::coalesce(broadcast_abstract, "")),
    year = as.integer(stringr::str_extract(date, "\\d{4}$")),
    special = stringr::str_detect(program_title, "[Ss]pecial"),
    channel = stringr::str_extract(program_title, "^[A-Z]+"),
    weight = parse_hms(broadcast_duration),
    advertising = year >= 2020 & stringr::str_detect(
      dplyr::coalesce(broadcast_title, ""), stringr::regex(advertising, ignore_case = TRUE)
    ),
    indexer_style = stringr::str_detect(abstract, "^\\(")
  ) |>
  dplyr::group_by(year, channel) |>
  dplyr::mutate(text_kind = if (mean(indexer_style[!advertising]) < 0.5) "transcript" else "abstract") |>
  dplyr::ungroup()
stopifnot(!anyNA(archive$year))
saveRDS(archive, file.path(derived_dir, "archive_all.rds"))

# 1. The frame. The 2020 sampler drew 100 segments per year, including specials for 1968-77 and excluding them
# from 1978 on, from all channels. It also dropped 40 gold-standard rows by position; those cannot be identified.
frame <- archive |>
  dplyr::filter(nchar(abstract) > 50, !is.na(weight), weight > 0, !advertising) |>
  dplyr::filter(!purrr::reduce(purrr::map(boilerplate, \(b) stringr::str_detect(abstract, stringr::fixed(b))), `|`)) |>
  dplyr::mutate(in_frame = year <= 1977 | !special)
n_all <- frame |> dplyr::count(year, name = "n_all")
frame <- frame |> dplyr::filter(in_frame)

# 2. Successive-sampling parameter per year.
theta <- frame |>
  dplyr::group_by(year) |>
  dplyr::summarise(
    n_frame = dplyr::n(), sum_weight = sum(weight), theta = successive_theta(weight, sample_per_year),
    .groups = "drop"
  )
frame <- frame |>
  dplyr::left_join(theta, by = "year") |>
  dplyr::mutate(pi = inclusion_probability(weight, theta))

# 3. Durations from the printed range.
range <- split_range(frame$broadcast_time)
recomputed <- recompute_duration(range$start, range$end)
frame <- frame |>
  dplyr::mutate(
    duration_recomputed = recomputed$duration,
    duration_status = recomputed$status,
    duration_class = classify_duration(weight, duration_recomputed, duration_status)
  )
saveRDS(frame, file.path(derived_dir, "archive_frame.rds"))

sample <- readr::read_csv(
  file.path(out_dir, "sample_segments.csv"),
  col_types = readr::cols(.default = readr::col_character()), lazy = FALSE
)
year_totals <- theta |>
  dplyr::left_join(n_all, by = "year") |>
  dplyr::left_join(
    frame |>
      dplyr::group_by(year) |>
      dplyr::summarise(
        frame = ifelse(dplyr::first(year) <= 1977, "all_programs", "regular_programs"),
        sum_duration_recomputed = sum(duration_recomputed, na.rm = TRUE),
        n_duration_unusable = sum(is.na(duration_recomputed)),
        n_network_regular = sum(channel %in% networks & !special),
        sum_weight_network_regular = sum(weight[channel %in% networks & !special]),
        .groups = "drop"
      ),
    by = "year"
  ) |>
  dplyr::left_join(
    sample |> dplyr::distinct(year = as.integer(year), broadcasts_in_year_reported = as.integer(broadcasts_in_year)),
    by = "year"
  ) |>
  dplyr::select(
    year, frame, n_all, n_frame, broadcasts_in_year_reported, sum_weight, theta, sum_duration_recomputed,
    n_duration_unusable, n_network_regular, sum_weight_network_regular
  )
message("Frame size minus reported broadcasts_in_year, by year:")
print(with(year_totals, setNames(n_all - broadcasts_in_year_reported, year)))

resolved <- resolve_duration(frame$weight, frame$duration_recomputed)
frame <- frame |>
  dplyr::mutate(
    duration_source = resolved$source,
    duration = impute_duration(resolved$duration, channel, year, special)
  )
channel_year <- frame |>
  dplyr::group_by(year, channel, special) |>
  dplyr::summarise(
    n_segments = dplyr::n(), sum_weight = sum(weight), text_kind = dplyr::first(text_kind),
    n_duration_usable = sum(!is.na(duration_recomputed)),
    sum_duration_recomputed = sum(duration_recomputed, na.rm = TRUE),
    sum_duration = sum(duration), programme_days = dplyr::n_distinct(date),
    .groups = "drop"
  )

# How the index is cut: segments and airtime per programme-day, and repeated abstracts within a programme-day.
programme_days <- frame |>
  dplyr::filter(!special, channel %in% networks) |>
  dplyr::group_by(year, channel, date) |>
  dplyr::summarise(
    segments = dplyr::n(), hours = sum(duration) / 3600,
    duplicate_abstracts = dplyr::n() - dplyr::n_distinct(abstract), .groups = "drop"
  ) |>
  dplyr::group_by(year, channel) |>
  dplyr::summarise(
    days = dplyr::n(), segments_per_day = stats::median(segments), hours_per_day = stats::median(hours),
    duplicate_share = sum(duplicate_abstracts) / sum(segments), .groups = "drop"
  )

# 4. Matching. Candidates share the sampled segment's date and program; the best longest-common-subsequence
# similarity of the first 300 key characters wins when it is clear enough. The archive repeats some abstracts
# within a programme (hearing coverage split into segments, weather notes); the sampled weight then decides.
sample_key <- sample |>
  dplyr::transmute(sample_id, date, program_title,
    year = as.integer(year), weight_sample = as.numeric(broadcast_time),
    key = substr(match_key(broadcast_abstract), 1, 300)
  )
frame_key <- frame |>
  dplyr::transmute(row, date, program_title, weight, key = substr(match_key(abstract), 1, 300)) |>
  dplyr::semi_join(sample_key, by = c("date", "program_title"))
candidates <- split(frame_key, paste(frame_key$date, frame_key$program_title))
match_one <- function(s) {
  c <- candidates[[paste(s$date, s$program_title)]]
  if (is.null(c)) {
    return(tibble::tibble(
      archive_row = NA_integer_, score = NA_real_, margin = NA_real_, weight_agrees = NA, n_candidates = 0L
    ))
  }
  sims <- stringdist::stringsim(s$key, c$key, method = "lcs")
  agrees <- c$weight == s$weight_sample
  o <- order(sims, agrees, decreasing = TRUE)
  tibble::tibble(
    archive_row = c$row[o[1]], score = sims[o[1]], margin = sims[o[1]] - ifelse(length(sims) > 1, sims[o[2]], 0),
    weight_agrees = agrees[o[1]], n_candidates = nrow(c)
  )
}
message("Matching ", nrow(sample_key), " sampled segments")
matches <- purrr::map(seq_len(nrow(sample_key)), \(i) match_one(sample_key[i, ])) |>
  purrr::list_rbind()
sample_cols <- sample_key |> dplyr::select(sample_id, year, weight_sample)
matches <- dplyr::bind_cols(sample_cols, matches) |>
  dplyr::mutate(match_kind = dplyr::case_when(
    is.na(archive_row) ~ "no_candidates",
    score >= 0.7 & (margin >= 0.1 | weight_agrees) ~ "matched",
    TRUE ~ "review"
  )) |>
  dplyr::left_join(
    frame |> dplyr::select(
      archive_row = row, archive_duration = weight, archive_time_range = broadcast_time,
      duration_recomputed, duration_status, duration_class, pi
    ),
    by = "archive_row"
  ) |>
  dplyr::select(
    sample_id, year, match_kind, score, margin, n_candidates, archive_row, weight_sample, archive_duration,
    weight_agrees, archive_time_range, duration_recomputed, duration_status, duration_class, pi
  )
message("Match kinds:")
print(table(matches$match_kind))
message(
  "Sampled weight equals matched archive duration: ", sum(matches$weight_agrees, na.rm = TRUE),
  " of ", sum(matches$match_kind == "matched")
)
print(table(matches$duration_class, useNA = "ifany"))

# 5. Monte Carlo check of the inclusion-probability formula for the first and a mid-series year.
pi_check <- purrr::map(c(1968L, 1995L), \(y) {
  f <- frame[frame$year == y, ]
  reps <- 2000
  hits <- integer(nrow(f))
  for (r in seq_len(reps)) {
    drawn <- sample.int(nrow(f), sample_per_year, prob = f$weight)
    hits[drawn] <- hits[drawn] + 1L
  }
  f |>
    dplyr::mutate(pi_mc = hits / reps, weight_bin = cut(weight, c(0, 60, 120, 240, 600, 3600, Inf), right = TRUE)) |>
    dplyr::group_by(year, weight_bin) |>
    dplyr::summarise(
      n_units = dplyr::n(), pi_formula = mean(pi), pi_monte_carlo = mean(pi_mc), replicates = reps,
      .groups = "drop"
    )
}) |>
  purrr::list_rbind()
print(pi_check)

# The texts the LLM annotator reads (llm/annotate.py), with the sampled segments marked. Derived, not committed.
annotation_frame <- frame |>
  dplyr::left_join(dplyr::select(matches, archive_row, sample_id), by = c("row" = "archive_row")) |>
  dplyr::select(
    archive_row = row, year, channel, special, text_kind, sample_id, weight, duration, duration_source, abstract
  )
readr::write_csv(annotation_frame, file.path(derived_dir, "frame_texts.csv.gz"), na = "")

write <- \(x, name) readr::write_csv(x, file.path(out_dir, name), na = "")
write(dplyr::select(annotation_frame, -abstract), "archive_frame.csv.gz")
write(year_totals, "archive_year_totals.csv")
write(channel_year, "archive_channel_year.csv")
write(matches, "archive_matches.csv")
write(pi_check, "archive_pi_check.csv")
write(programme_days, "archive_programme_days.csv")
# Clock times of every row of the regular network newscasts in the years the Internet Archive's captions overlap the
# index, for lining caption moments up with what was on air at the same second (R/captions.R): stories (the frame's
# rows), commercial breaks (titled "Commercial: ..." or "... COMMERCIALS ..."), and everything else (previews,
# upcoming items, sign-offs).
archive |>
  dplyr::filter(year %in% 2009:2021, channel %in% networks, !special, !is.na(broadcast_time)) |>
  dplyr::transmute(
    archive_row = row, channel, day = as.Date(sub("^[A-Za-z]+, ", "", date), "%b %d, %Y"), broadcast_time,
    kind = dplyr::case_when(
      row %in% frame$row ~ "story",
      stringr::str_detect(dplyr::coalesce(broadcast_title, ""), stringr::regex("commercial", ignore_case = TRUE)) ~
        "commercial",
      TRUE ~ "other"
    )
  ) |>
  write("archive_segment_times.csv")
extracts <- c(
  "archive_year_totals.csv", "archive_channel_year.csv", "archive_matches.csv", "archive_pi_check.csv",
  "archive_programme_days.csv", "archive_segment_times.csv", "archive_frame.csv.gz"
)
hashes <- vapply(extracts, \(f) digest::digest(file = file.path(out_dir, f), algo = "sha256"), character(1))
writeLines(paste0(hashes, "  ", extracts), file.path(out_dir, "archive_extract.sha256"))
message("Wrote ", paste(extracts, collapse = ", "))
