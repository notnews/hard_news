# Match the regular-program sample in the manuscript and the regressions.
segments <- read.csv("data/final_data.csv", stringsAsFactors = FALSE)
network <- subset(segments, channel %in% c("ABC", "CBS", "NBC"))
df_f8 <- subset(network, !special)

stopifnot(
  !anyDuplicated(segments$sample_id),
  all(table(segments$year) == 100),
  nrow(network) == 4111,
  nrow(df_f8) == 3928,
  sum(is.na(df_f8$news_majority)) == 10,
  sum(is.na(df_f8$geography_majority)) == 195,
  sum(!segments$special & segments$broadcast_time > 10800) == 375,
  sum(segments$special & segments$broadcast_time > 10800) == 27
)

if (sys.nframe() == 0) {
  for (sample_data in list(network, df_f8)) {
    print(with(sample_data, table(year < 1978, special)))
    print(with(sample_data, table(year, news_majority, useNA = "ifany")))
    print(with(sample_data, table(year, geography_majority, useNA = "ifany")))
    late <- subset(sample_data, year >= 2005)
    print(table(late$news_majority, useNA = "ifany"))
  }
}

# Include a zero when no segment received a label in a year. Missing and
# unclear judgments stay in the total number of sampled segments.
annual_shares <- function(year, label, categories) {
  counts <- table(year, factor(label, levels = categories))
  shares <- sweep(counts, 1, table(year), "/")
  data.frame(
    year = rep(as.integer(rownames(counts)), times = ncol(counts)),
    label = rep(categories, each = nrow(counts)),
    share = as.vector(shares)
  )
}
