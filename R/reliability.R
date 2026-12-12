# Agreement among the three coders of each segment. Both irr functions are called with the orientation they
# document: kappam.fleiss takes subjects in rows, kripp.alpha takes raters in rows.

rating_matrix <- function(judgments, variable) {
  judgments |>
    dplyr::select(sample_id, position, value = dplyr::all_of(variable)) |>
    tidyr::pivot_wider(names_from = position, values_from = value) |>
    dplyr::select(-sample_id) |>
    as.matrix()
}

pairwise_agreement <- \(m) mean(c(m[, 1] == m[, 2], m[, 1] == m[, 3], m[, 2] == m[, 3]))
unanimous_agreement <- \(m) mean(m[, 1] == m[, 2] & m[, 2] == m[, 3])
fleiss_kappa <- \(m) irr::kappam.fleiss(m)$value
krippendorff_alpha <- function(m) {
  codes <- matrix(as.integer(factor(m)), nrow = nrow(m))
  irr::kripp.alpha(t(codes), method = "nominal")$value
}

reliability_measures <- function(m) {
  tibble::tibble(
    measure = c("pairwise", "unanimous", "fleiss_kappa", "krippendorff_alpha"),
    value = c(pairwise_agreement(m), unanimous_agreement(m), fleiss_kappa(m), krippendorff_alpha(m)),
    n_units = nrow(m)
  )
}

# Measures for each variable, with not-clear kept as a category and with segments any coder called not clear
# set aside.
reliability_table <- function(judgments) {
  purrr::map(c("news", "geography"), \(v) {
    m <- rating_matrix(judgments, v)
    clear <- rowSums(m == "not_clear") == 0
    dplyr::bind_rows(
      reliability_measures(m) |> dplyr::mutate(variable = v, sample = "all"),
      reliability_measures(m[clear, ]) |> dplyr::mutate(variable = v, sample = "clear")
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::select(variable, sample, measure, value, n_units)
}

gold_accuracy <- function(gold) {
  dplyr::bind_rows(
    tibble::tibble(
      variable = c("news", "geography"), rule = "any_accepted",
      correct = c(sum(gold_correct(gold$news, gold$news_gold)), sum(gold_correct(gold$geography, gold$geography_gold)))
    ),
    tibble::tibble(
      variable = c("news", "geography"), rule = "earlier_draft",
      correct = c(
        sum(gold_correct_old_rule(gold$news, gold$news_gold_raw, "news")),
        sum(gold_correct_old_rule(gold$geography, gold$geography_gold_raw, "geography"))
      )
    )
  ) |>
    dplyr::mutate(n = nrow(gold), accuracy = correct / n)
}

# Workers who coded sampled segments: their workload and gold accuracy. Identified by the dense coder index.
coder_table <- function(judgments, gold) {
  work <- judgments |> dplyr::count(worker_id, coder, name = "n_work")
  gold |>
    dplyr::mutate(news_ok = gold_correct(news, news_gold), geography_ok = gold_correct(geography, geography_gold)) |>
    dplyr::group_by(worker_id) |>
    dplyr::summarise(
      n_gold = dplyr::n(), gold_news = mean(news_ok), gold_geography = mean(geography_ok), .groups = "drop"
    ) |>
    dplyr::inner_join(work, by = "worker_id") |>
    dplyr::select(coder, n_work, n_gold, gold_news, gold_geography) |>
    dplyr::arrange(coder)
}
