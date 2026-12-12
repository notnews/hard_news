# The captions replication, 2010-2021. Each sampled moment is a second of a recorded network newscast; the story on
# air at that second was coded from the captions around it (llm/caption_annotate.py). A moment lands in a story with
# probability proportional to the story's length, so the weighted share of story moments that are soft estimates the
# soft share of news airtime, the paper's estimand.

caption_kinds <- c("story", "headlines", "commercial", "other", "no_caption")

read_caption_codes <- function(dir = raw_dir) {
  sample <- readr::read_csv(file.path(dir, "captions_sample.csv.gz"), show_col_types = FALSE)
  codes <- readr::read_csv(
    file.path(dir, "captions_codes.csv.gz"),
    col_types = readr::cols(.default = "c"), show_col_types = FALSE
  ) |>
    dplyr::transmute(moment_id = as.integer(moment_id), status, kind, story, news, geography)
  # notnews's two questions, asked of story moments only; NA where the rubric returned no usable codes.
  notnews <- readr::read_csv(
    file.path(dir, "captions_codes_notnews.csv.gz"),
    col_types = readr::cols(.default = "c"), show_col_types = FALSE
  ) |>
    dplyr::transmute(
      moment_id = as.integer(moment_id), notnews_status = status,
      political_relevance = as.integer(political_relevance), societal_focus = as.integer(societal_focus),
      notnews_label = label
    )
  dplyr::inner_join(sample, codes, by = "moment_id") |>
    dplyr::left_join(notnews, by = "moment_id") |>
    dplyr::mutate(
      notnews_coded = notnews_status %in% c("classified", "discordant"),
      nonpolitical = ifelse(notnews_coded, 1 - political_relevance, NA_real_),
      neither = ifelse(notnews_coded, as.numeric(dplyr::coalesce(notnews_label == "soft", FALSE)), NA_real_),
      nosocietal = ifelse(notnews_coded, 1 - societal_focus, NA_real_),
      kind = dplyr::if_else(status %in% c("no_caption", "no_page"), "no_caption", kind),
      is_story = kind == "story" & !is.na(news) & news %in% c("hard", "soft"),
      soft = as.numeric(news == "soft"),
      local = as.numeric(geography == "local"),
      national = as.numeric(geography == "national"),
      international = as.numeric(geography == "international")
    )
}

# One moment per broadcast, so moments are the sampling units; strata are network x year x weekday/weekend.
caption_design <- function(codes) {
  survey::svydesign(ids = ~1, strata = ~stratum, weights = ~weight_minutes, data = codes)
}

caption_shares <- function(design, outcomes = c("soft", "local", "national", "international"), by = "year") {
  stories <- subset(design, is_story)
  purrr::map(outcomes, \(o) {
    est <- survey::svyby(
      stats::as.formula(paste0("~", o)), stats::reformulate(by), stories, survey::svymean, na.rm = TRUE
    )
    tibble::as_tibble(est) |>
      dplyr::rename(estimate = dplyr::all_of(o)) |>
      dplyr::mutate(outcome = o)
  }) |>
    purrr::list_rbind()
}

# Where the recorded airtime goes: stories, headlines and teases, commercials, everything else.
caption_mix <- function(design) {
  data <- design$variables
  purrr::map(caption_kinds, \(k) {
    design$variables$this_kind <- as.numeric(data$kind == k)
    tibble::as_tibble(survey::svyby(~this_kind, ~year, design, survey::svymean)) |>
      dplyr::transmute(year, kind = k, estimate = this_kind, se)
  }) |>
    purrr::list_rbind()
}

# Year by year against the paper's estimates in the overlap, the pooled gap and the trend in the gap. The paper's
# estimates and the captions come from independent samples, so their variances add.
caption_overlap <- function(captions, paper, years) {
  gaps <- dplyr::inner_join(
    dplyr::filter(captions, year %in% years) |> dplyr::select(outcome, year, captions = estimate, captions_se = se),
    dplyr::filter(paper, year %in% years) |> dplyr::select(outcome, year, paper = estimate, paper_se = se),
    by = c("outcome", "year")
  ) |>
    dplyr::mutate(gap = captions - paper, gap_se = sqrt(captions_se^2 + paper_se^2))
  pooled <- gaps |>
    dplyr::group_by(outcome) |>
    dplyr::group_modify(\(g, key) {
      fit <- summary(stats::lm(gap ~ year, data = g, weights = 1 / g$gap_se^2))$coefficients
      tibble::tibble(
        gap = mean(g$gap), gap_se = sqrt(sum(g$gap_se^2)) / nrow(g),
        trend = fit["year", "Estimate"], trend_se = fit["year", "Std. Error"]
      )
    }) |>
    dplyr::ungroup()
  list(yearly = gaps, pooled = pooled)
}

# Every row of Vanderbilt's regular network newscasts (written by the archive extractor) with its kind (story,
# commercial, other) and its clock times relative to the start of the night's half hour.
vanderbilt_segments <- function(years, dir = raw_dir) {
  clock <- \(x) {
    as.numeric(strptime(x, "%I:%M:%S %p", tz = "UTC") - strptime("00:00:00", "%H:%M:%S", tz = "UTC"), units = "secs")
  }
  readr::read_csv(file.path(dir, "archive_segment_times.csv"), show_col_types = FALSE) |>
    dplyr::filter(as.integer(format(day, "%Y")) %in% years) |>
    dplyr::mutate(c0 = clock(sub("-.*", "", broadcast_time)), c1 = clock(sub(".*-", "", broadcast_time))) |>
    dplyr::filter(!is.na(c0), !is.na(c1), c1 > c0) |>
    dplyr::group_by(channel, day) |>
    dplyr::mutate(s0 = c0 - floor(min(c0) / 1800) * 1800, s1 = c1 - floor(min(c0) / 1800) * 1800) |>
    dplyr::ungroup() |>
    dplyr::select(network = channel, day, s0, s1, row = archive_row, v_kind = kind)
}

# Seconds from the half hour to the start of the recording, from the identifier's UTC start (..._223437_... began
# 4 min 37 s after 22:30).
recording_start <- function(identifier) {
  hms <- stringr::str_match(identifier, "_\\d{8}_(\\d{2})(\\d{2})(\\d{2})_")
  (as.integer(hms[, 3]) %% 30) * 60 + as.integer(hms[, 4])
}

# The Vanderbilt row, if any, on air at each moment, with the moment shifted by its network's clock offset, and how
# far the moment sits from that row's nearest edge.
segment_at <- function(moments, segments, shift) {
  moments |>
    dplyr::mutate(
      day = as.Date(aired), t = recording_start(identifier) + minute * 60 + second + shift[network]
    ) |>
    dplyr::inner_join(segments, by = c("network", "day"), relationship = "many-to-many") |>
    dplyr::filter(t >= s0, t < s1) |>
    dplyr::group_by(moment_id) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    dplyr::transmute(moment_id, row, v_kind, edge = pmin(t - s0, s1 - t))
}

# Each network's offset between its recordings and Vanderbilt's clock: the shift at which the model's story and
# commercial moments most often land in Vanderbilt rows of the same kind.
caption_offsets <- function(moments, segments, shifts = seq(-120, 120, 5)) {
  timed <- dplyr::filter(moments, kind %in% c("story", "commercial"))
  purrr::map(networks, \(n) {
    m <- dplyr::filter(timed, network == n)
    fit <- vapply(shifts, \(s) {
      at <- dplyr::inner_join(m, segment_at(m, segments, stats::setNames(s, n)), by = "moment_id") |>
        dplyr::filter(v_kind %in% c("story", "commercial"))
      mean(at$kind == at$v_kind)
    }, numeric(1))
    tibble::tibble(network = n, shift = shifts[which.max(fit)], agreement = max(fit), moments = nrow(m))
  }) |>
    purrr::list_rbind()
}

# Moment-level agreement with the model's codes of the Vanderbilt abstract on air at the same second, away from row
# edges where the clocks' 10-second resolution and caption lag make the match uncertain; and the model's kind of
# airtime against the kind of Vanderbilt row on air.
caption_story_agreement <- function(moments, segments, offsets, labels, min_edge = 20) {
  shift <- stats::setNames(offsets$shift, offsets$network)
  matched <- dplyr::inner_join(moments, segment_at(moments, segments, shift), by = "moment_id")
  abstract_codes <- labels |> dplyr::select(row = archive_row, v_news = news_llm, v_geography = geography_llm)
  pairs <- matched |>
    dplyr::filter(is_story, v_kind == "story", edge >= min_edge) |>
    dplyr::inner_join(abstract_codes, by = "row") |>
    dplyr::filter(v_news %in% c("hard", "soft"))
  list(
    pairs = pairs,
    agreement = tibble::tibble(
      dimension = c("news", "geography"),
      moments = nrow(pairs),
      agree = c(mean(pairs$news == pairs$v_news), mean(pairs$geography == pairs$v_geography, na.rm = TRUE))
    ),
    kinds = matched |>
      dplyr::filter(edge >= min_edge) |>
      dplyr::count(kind, v_kind)
  )
}
