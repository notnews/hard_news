codes_path <- file.path(raw_dir, "captions_codes.csv.gz")
if (file.exists(codes_path)) {
  prepared <- readRDS(prepared_data_file)
  est <- readRDS(estimates_file)
  outcomes <- c("soft", "local")
  codes <- read_caption_codes()
  design <- caption_design(codes)
  shares <- caption_shares(design)
  by_network <- caption_shares(design, by = c("year", "network"))
  mix <- caption_mix(design)
  # The notnews rubric's readings, on the story moments it coded; uncoded is a share of all story moments.
  notnews_outcomes <- c("nonpolitical", "neither", "nosocietal")
  notnews_shares <- caption_shares(design, notnews_outcomes)
  notnews_uncoded <- survey::svyby(
    ~uncoded, ~year, subset(stats::update(design, uncoded = as.numeric(!notnews_coded)), is_story), survey::svymean
  ) |>
    tibble::as_tibble() |>
    dplyr::transmute(year, estimate = uncoded, se, outcome = "uncoded")

  # The paper's yearly estimates (the archive's codes corrected by the hand-coded sample) where the two overlap.
  paper <- est$shares_year_ppi |>
    dplyr::filter(estimand == "airtime") |>
    dplyr::mutate(year = as.integer(year))
  overlap <- caption_overlap(shares, paper, caption_overlap_years)
  consistent <- overlap$pooled |>
    dplyr::filter(outcome %in% outcomes) |>
    dplyr::mutate(within = abs(gap) <= caption_tolerance)

  # Vanderbilt indexes every network newscast through 2014, and ABC with CBS and NBC in part after it.
  segments <- vanderbilt_segments(caption_years)
  timed <- codes
  offsets <- caption_offsets(timed, segments)
  agreement <- caption_story_agreement(timed, segments, offsets, prepared$llm_labels, caption_min_edge)

  retest_path <- file.path(raw_dir, "captions_retest.csv.gz")
  retest <- if (file.exists(retest_path)) {
    again <- readr::read_csv(retest_path, col_types = readr::cols(.default = "c"), show_col_types = FALSE) |>
      dplyr::filter(status == "classified") |>
      dplyr::transmute(moment_id = as.integer(moment_id), news_again = news, geography_again = geography)
    pairs <- dplyr::inner_join(dplyr::filter(codes, is_story), again, by = "moment_id")
    tibble::tibble(
      dimension = c("news", "geography"), moments = nrow(pairs),
      agree = c(mean(pairs$news == pairs$news_again), mean(pairs$geography == pairs$geography_again, na.rm = TRUE))
    )
  }

  saveRDS(
    list(
      shares = shares, by_network = by_network, mix = mix, overlap = overlap, consistent = consistent,
      offsets = offsets, agreement = agreement$agreement, kinds = agreement$kinds, retest = retest,
      notnews = dplyr::bind_rows(notnews_shares, notnews_uncoded)
    ),
    captions_file
  )

  label_outcome <- \(x) factor(outcome_labels[x], levels = outcome_labels[outcomes])
  curve <- est$curves |>
    dplyr::filter(
      estimand == "airtime", method == "archive", span == "stable", df == spline_df, outcome %in% outcomes,
      year >= min(caption_years) - 2
    )
  point_kinds <- c(paper = "Paper, yearly", captions = "Captions, yearly")
  points <- dplyr::bind_rows(
    dplyr::filter(paper, outcome %in% outcomes, year >= min(caption_years) - 1, year <= max(caption_overlap_years)) |>
      dplyr::mutate(kind = "paper"),
    dplyr::filter(shares, outcome %in% outcomes) |> dplyr::mutate(kind = "captions")
  ) |>
    dplyr::mutate(
      outcome = label_outcome(outcome), lower = estimate - 1.96 * se, upper = estimate + 1.96 * se,
      kind = factor(point_kinds[kind], levels = point_kinds)
    )
  plot_captions <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = dplyr::mutate(curve, outcome = label_outcome(outcome)),
      ggplot2::aes(year, ymin = lower, ymax = upper), fill = method_colours[["posterior"]], alpha = 0.18
    ) +
    ggplot2::geom_line(
      data = dplyr::mutate(curve, outcome = label_outcome(outcome)),
      ggplot2::aes(year, fitted), colour = method_colours[["posterior"]], linewidth = 0.7
    ) +
    ggplot2::geom_pointrange(
      data = points, ggplot2::aes(year, estimate, ymin = lower, ymax = upper, colour = kind),
      position = ggplot2::position_dodge(width = 0.4), size = 0.2, linewidth = 0.4
    ) +
    ggplot2::scale_colour_manual(values = stats::setNames(c("grey55", "#C7641E"), point_kinds), name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(2008, 2022, 2)) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
    ggplot2::facet_wrap(~outcome, ncol = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = "Share of news airtime") +
    theme_paper()
  save_evidence(plot_captions, "captions")

  shares |>
    dplyr::arrange(year, match(outcome, names(outcome_labels))) |>
    dplyr::transmute(column = outcome_labels[outcome], term = as.character(year), estimate, se) |>
    write_estimates(file.path(table_dir, "captions.tex"))

  pooled_rows <- overlap$yearly |>
    dplyr::filter(outcome %in% outcomes) |>
    dplyr::group_by(outcome) |>
    dplyr::summarise(
      captions = mean(captions), captions_se = sqrt(sum(captions_se^2)) / dplyr::n(),
      paper = mean(paper), paper_se = sqrt(sum(paper_se^2)) / dplyr::n(),
      gap = mean(gap), gap_se = sqrt(sum(gap_se^2)) / dplyr::n(), .groups = "drop"
    ) |>
    dplyr::mutate(year = paste0(min(caption_overlap_years), "--", max(caption_overlap_years)))
  yearly_rows <- dplyr::filter(overlap$yearly, outcome %in% outcomes) |> dplyr::mutate(year = as.character(year))
  dplyr::bind_rows(yearly_rows, pooled_rows) |>
    tidyr::pivot_longer(c(captions, paper, gap), names_to = "source", values_to = "estimate") |>
    dplyr::mutate(
      se = dplyr::case_when(source == "captions" ~ captions_se, source == "paper" ~ paper_se, TRUE ~ gap_se),
      column = paste0(outcome_labels[outcome], ", ", c(captions = "captions", paper = "paper", gap = "gap")[source])
    ) |>
    dplyr::arrange(match(outcome, outcomes), match(source, c("captions", "paper", "gap"))) |>
    dplyr::transmute(column, term = year, estimate, se) |>
    write_estimates(file.path(table_dir, "captions_overlap.tex"))

  kind_labels <- c(
    story = "Story", headlines = "Headlines and teases", commercial = "Commercial", other = "Other",
    no_caption = "No captions"
  )
  mix |>
    dplyr::transmute(column = kind_labels[kind], term = as.character(year), estimate, se) |>
    write_estimates(file.path(table_dir, "captions_mix.tex"))

  notnews_labels <- c(
    soft = "Topic scheme", nonpolitical = "Not public affairs", neither = "Neither",
    nosocietal = "No social consequences", uncoded = "Not coded"
  )
  dplyr::bind_rows(dplyr::filter(shares, outcome == "soft"), notnews_shares, notnews_uncoded) |>
    dplyr::arrange(year, match(outcome, names(notnews_labels))) |>
    dplyr::transmute(column = notnews_labels[outcome], term = as.character(year), estimate, se) |>
    write_estimates(file.path(table_dir, "captions_notnews.tex"))

  fmt_pct <- \(x) formatC(100 * x, format = "f", digits = precision$probability)
  dplyr::bind_rows(
    dplyr::transmute(
      agreement$agreement,
      check = c(news = "Soft or hard, same story", geography = "Geography, same story")[dimension],
      moments, agree = fmt_pct(agree)
    ),
    if (!is.null(retest)) {
      dplyr::transmute(
        retest,
        check = c(news = "Soft or hard, coded twice", geography = "Geography, coded twice")[dimension],
        moments, agree = fmt_pct(agree)
      )
    }
  ) |>
    write_data_table(file.path(table_dir, "captions_agreement.tex"), c("Check", "Moments", "Agree (\\%)"), "lrr")

  at <- \(o, y) shares$estimate[shares$outcome == o & shares$year == y]
  values <- c(
    captionFirst = min(caption_years), captionLast = max(caption_years),
    captionOverlapFirst = min(caption_overlap_years), captionOverlapLast = max(caption_overlap_years),
    captionMoments = prettyNum(nrow(codes), big.mark = ","),
    captionStories = prettyNum(sum(codes$is_story), big.mark = ","),
    captionTolerance = fmt_share(caption_tolerance), captionMinEdge = caption_min_edge,
    captionStoryMoments = prettyNum(agreement$agreement$moments[1], big.mark = ",")
  )
  for (o in outcomes) {
    p <- consistent[consistent$outcome == o, ]
    values[[paste0(o, "CaptionGap")]] <- signed(p$gap)
    values[[paste0(o, "CaptionGapSe")]] <- fmt_share(p$gap_se)
    values[[paste0(o, "CaptionTrend")]] <- signed(p$trend)
    values[[paste0(o, "CaptionTrendSe")]] <- fmt_share(p$trend_se)
    values[[paste0(o, "CaptionFirst")]] <- fmt_share(at(o, min(caption_years)))
    values[[paste0(o, "CaptionLast")]] <- fmt_share(at(o, max(caption_years)))
  }
  nn_at <- \(o, y) notnews_shares$estimate[notnews_shares$outcome == o & notnews_shares$year == y]
  for (o in c("nonpolitical", "neither")) {
    values[[paste0(o, "CaptionFirst")]] <- fmt_share(nn_at(o, min(caption_years)))
    values[[paste0(o, "CaptionLast")]] <- fmt_share(nn_at(o, max(caption_years)))
  }
  values[["captionNotnewsUncoded"]] <- prettyNum(sum(codes$is_story & !codes$notnews_coded), big.mark = ",")
  frame <- readr::read_csv(file.path(raw_dir, "captions_frame.csv.gz"), show_col_types = FALSE)
  values[["captionBroadcasts"]] <- prettyNum(nrow(frame), big.mark = ",")
  values[["captionPerNetworkYear"]] <- nrow(codes) / (length(caption_years) * dplyr::n_distinct(codes$network))
  # Where the Vanderbilt index has a commercial row at the same second: the model's commercials, and the moments
  # with no captions at all.
  in_break <- \(k) with(agreement$kinds, sum(n[kind == k & v_kind == "commercial"]) / sum(n[kind == k]))
  values[["captionAdInBreak"]] <- fmt_pct(in_break("commercial"))
  values[["captionUncaptionedInBreak"]] <- fmt_pct(in_break("no_caption"))
  for (net in offsets$network) values[[paste0("captionOffset", net)]] <- offsets$shift[offsets$network == net]
  if (!is.null(retest)) {
    values[["captionRetestMoments"]] <- retest$moments[1]
    values[["captionRetestNews"]] <- fmt_pct(retest$agree[1])
    values[["captionRetestGeography"]] <- fmt_pct(retest$agree[2])
  }
  values[["captionNewsAgree"]] <- fmt_pct(agreement$agreement$agree[1])
  values[["captionGeographyAgree"]] <- fmt_pct(agreement$agreement$agree[2])
  write_macros(values, file.path(table_dir, "macros_captions.tex"))
}
