# Durations in the Vanderbilt archive and the sampled segments.
#
# The archive prints each segment's clock range ("06:21:50 pm-06:22:40 pm") and a duration field derived from it.
# When the printed end clock precedes the start clock, the archive's field wrapped around midnight
# ("23:44:50" for "12:21:50 am-12:06:40 am"). The 2020 sampler weighted segments by that field. These functions
# recover the duration from the printed range, classify how the archive's field relates to it, impute a duration
# when the range is unusable, and compute the probability that the sampler selected a segment.

# Seconds since midnight from "hh:mm:ss am", "hh:mm:ss" or "12H 21M 50S". Without am/pm the 12-hour clock is kept.
parse_clock <- function(x) {
  x <- tolower(trimws(x))
  m <- stringr::str_match(x, "^(\\d{1,2})[:h]\\s*(\\d{1,2})[:m]\\s*(\\d{1,2})s?\\s*(am|pm)?$")
  h <- as.integer(m[, 2])
  ap <- m[, 5]
  h <- ifelse(is.na(ap), h, h %% 12L + ifelse(ap == "pm", 12L, 0L))
  h * 3600 + as.integer(m[, 3]) * 60 + as.integer(m[, 4])
}

# "hh:mm:ss" to seconds, as the archive repository's duration_seconds() does.
parse_hms <- function(x) {
  m <- stringr::str_match(trimws(x), "^(\\d+):(\\d{2}):(\\d{2})$")
  as.integer(m[, 2]) * 3600 + as.integer(m[, 3]) * 60 + as.integer(m[, 4])
}

split_range <- function(x) {
  parts <- stringr::str_split_fixed(dplyr::coalesce(x, ""), "-", 2)
  tibble::tibble(start = parse_clock(parts[, 1]), end = parse_clock(parts[, 2]))
}

# A segment longer than max_duration (three hours) is not a news segment and is treated as unusable.
recompute_duration <- function(start, end, max_duration = 10800) {
  d <- end - start
  status <- dplyr::case_when(
    is.na(d) ~ "no_times",
    d < 0 ~ "end_before_start",
    d == 0 ~ "zero_length",
    d > max_duration ~ "over_max",
    TRUE ~ "consistent"
  )
  tibble::tibble(duration = ifelse(status == "consistent", d, NA_real_), status = status)
}

# How the archive's duration field relates to the printed range. When the printed end clock precedes the start
# clock the field is the difference wrapped past midnight ("wrapped"). In a second group the field exceeds the
# printed range by exactly 23 h 6 min: clocks offset by 54 minutes from the printed ones, wrapped past midnight
# ("offset"). "other" collects the rest: a range of several hours, a zero-length range, or a field and range
# that disagree by 54 minutes.
classify_duration <- function(archive, recomputed, status) {
  dplyr::case_when(
    status == "no_times" ~ "no_times",
    status == "consistent" & abs(archive - recomputed) <= 1 ~ "exact",
    status == "consistent" & abs(archive - recomputed - 43200) <= 1 ~ "plus_12h",
    status == "end_before_start" & archive >= 43200 ~ "wrapped",
    status == "consistent" & archive - recomputed > 80000 ~ "offset",
    TRUE ~ "other"
  )
}

# The archive's field is used when it is a plausible segment length; otherwise the printed range when it is
# consistent; otherwise the duration is imputed.
resolve_duration <- function(archive, recomputed, max_duration = 10800) {
  source <- dplyr::case_when(
    !is.na(archive) & archive > 0 & archive <= max_duration ~ "archive_field",
    !is.na(recomputed) ~ "printed_range",
    TRUE ~ "imputed"
  )
  duration <- dplyr::case_when(
    source == "archive_field" ~ archive, source == "printed_range" ~ recomputed, TRUE ~ NA_real_
  )
  tibble::tibble(duration = duration, source = source)
}

# Missing durations take the median of the usable durations in their group, then the overall median.
impute_duration <- function(duration, ...) {
  med <- stats::ave(duration, ..., FUN = \(x) stats::median(x, na.rm = TRUE))
  out <- ifelse(is.na(duration), med, duration)
  ifelse(is.na(out), stats::median(duration, na.rm = TRUE), out)
}

# dplyr::sample_n(weight =) calls sample.int(prob =, replace = FALSE): successive sampling, where each draw is
# proportional to the weights of the units not yet drawn. Rosen (1997) shows it is an order-sampling design whose
# inclusion probabilities are 1 - exp(-theta * w) with theta solving sum(1 - exp(-theta * w)) = n.
successive_theta <- function(weight, n) {
  stats::uniroot(\(theta) sum(1 - exp(-theta * weight)) - n, c(0, 1), extendInt = "upX", tol = 1e-12)$root
}

inclusion_probability <- function(weight, theta) 1 - exp(-theta * weight)

# Abstract text as a matching key: the 2020 sample stripped studio and quality notes from the archive text.
match_key <- function(x) {
  x <- stringr::str_remove_all(x, "\\((Studio|Report introduced|video [a-z ]+ tape)[^)]*\\)")
  stringr::str_remove_all(tolower(x), "[^a-z0-9]")
}
