# An alternative definition of soft news: notnews's two-axis rubric (political relevance and societal focus),
# coded by the same language model on the same abstracts, against the 2020 scheme. The comparison holds the
# coder, the sample and the design fixed and varies only the definition.

notnews_statuses <- c("classified", "discordant", "insufficient_evidence")

read_llm_sample_notnews <- function(dir = raw_dir) {
  read_strict_csv(file.path(dir, "llm_sample_codes_notnews.csv")) |>
    dplyr::transmute(
      sample_id,
      political_relevance = as.integer(political_relevance), societal_focus = as.integer(societal_focus),
      notnews_label = label, notnews_status = ifelse(startsWith(status, "invalid_response"), "invalid_response", status)
    ) |>
    assertr::assert(assertr::in_set(c(0L, 1L, NA)), political_relevance, societal_focus) |>
    assertr::assert(assertr::in_set(c("hard", "soft", NA)), notnews_label) |>
    assertr::assert(assertr::in_set(c(notnews_statuses, "invalid_response")), notnews_status)
}

# Outcomes under each definition. D1 is the 2020 scheme as the model coded it; D1* the measurement model's
# posterior; D2 "not politically relevant"; D3 notnews's own soft label, with discordant stories kept apart;
# D4 "no societal focus". The notnews outcomes are missing where the model returned no usable codes.
definition_outcomes <- function(segments, codes) {
  segments |>
    dplyr::left_join(codes, by = "sample_id") |>
    dplyr::mutate(
      coded = notnews_status %in% c("classified", "discordant"),
      d1_soft = as.numeric(news_llm == "soft"),
      d1_posterior = p_soft,
      d1_posterior_coded = ifelse(coded, p_soft, NA_real_),
      d2_nonpolitical = ifelse(coded, 1 - political_relevance, NA_real_),
      d3_soft = ifelse(coded, as.numeric(dplyr::coalesce(notnews_label == "soft", FALSE)), NA_real_),
      d3_hard = ifelse(coded, as.numeric(dplyr::coalesce(notnews_label == "hard", FALSE)), NA_real_),
      d3_discordant = as.numeric(coded & notnews_status == "discordant"),
      d3_uncoded = as.numeric(!coded),
      d4_nosocietal = ifelse(coded, 1 - societal_focus, NA_real_)
    )
}

definition_labels <- c(
  d1_soft = "Soft news, from the model's codes alone",
  d1_posterior = "Soft news, as in the paper",
  d1_posterior_coded = "Soft news, as in the paper, on the abstracts the rubric coded",
  d2_nonpolitical = "Not about public affairs",
  d3_soft = "Neither public affairs nor social consequences",
  d4_nosocietal = "Does not develop social consequences",
  d3_discordant = "One of the two but not both",
  d3_uncoded = "Could not be coded"
)

# Curves and anchors for every definition on the same stable-span airtime design.
definition_curves <- function(outcomes, span, anchors) {
  design <- subset(news_design(outcomes, "airtime"), year %in% span)
  purrr::map(names(definition_labels), \(d) {
    fitted <- fit_curve(design, d, spline_df, span)
    at <- anchor_table(fitted, anchors)
    tibble::tibble(definition = d, curve = list(as.data.frame(fitted)), anchors = list(at))
  }) |>
    purrr::list_rbind()
}

# How the two definitions sort the same stories, weighted by airtime within the span.
definition_crosstab <- function(outcomes, span) {
  d <- outcomes |> dplyr::filter(domain, year %in% span, coded)
  dplyr::bind_rows(
    d |>
      dplyr::mutate(notnews = dplyr::coalesce(notnews_label, "discordant"), scheme2020 = news_llm) |>
      dplyr::group_by(scheme2020, notnews) |>
      dplyr::summarise(
        n = dplyr::n(), airtime_share = sum(w_airtime), mean_posterior_soft = mean(p_soft), .groups = "drop"
      ) |>
      dplyr::mutate(airtime_share = airtime_share / sum(airtime_share), table = "scheme2020_by_notnews"),
    d |>
      dplyr::group_by(political_relevance, societal_focus) |>
      dplyr::summarise(
        n = dplyr::n(), airtime_share = sum(w_airtime), mean_posterior_soft = mean(p_soft), .groups = "drop"
      ) |>
      dplyr::mutate(airtime_share = airtime_share / sum(airtime_share), table = "axes")
  )
}

# Stories the two definitions place differently, with the model's reasons under each, for reading.
definition_disagreements <- function(outcomes, codes_full, span, n = 25, seed = 20201001) {
  set.seed(seed)
  d <- outcomes |>
    dplyr::filter(domain, year %in% span, coded) |>
    dplyr::inner_join(codes_full, by = "sample_id") |>
    dplyr::mutate(kind = dplyr::case_when(
      news_llm == "soft" & dplyr::coalesce(notnews_label, "discordant") != "soft" ~ "2020 soft, notnews not soft",
      news_llm == "hard" & dplyr::coalesce(notnews_label, "") == "soft" ~ "2020 hard, notnews soft",
      TRUE ~ NA_character_
    )) |>
    dplyr::filter(!is.na(kind)) |>
    dplyr::group_by(kind) |>
    dplyr::slice_sample(n = n) |>
    dplyr::ungroup()
  d |>
    dplyr::select(
      kind, sample_id, year, channel, news_llm, notnews_label, notnews_status, political_relevance, societal_focus,
      political_relevance_justification, societal_focus_justification, abstract
    )
}
