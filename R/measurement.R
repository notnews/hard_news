# A measurement model for the labels (Dawid and Skene 1979), fitted with the rater package. The human coders
# share one confusion matrix: with a median of 15 items per coder, per-coder matrices are governed by their prior
# and predict the held-out gold keys worse (compare_measurement_models()). The LLM has its own matrix. The authors'
# gold key enters as a rater with a near-identity prior, which anchors the latent classes to the coding scheme.
# Items get a posterior over classes; the analysis uses those posteriors, not the modal label.

class_levels <- list(
  news = c("hard", "soft", "not_clear"), geography = c("local", "national", "international", "not_clear")
)

# One row per rating: item and rater as dense integers, rating as the class index.
ratings_long <- function(judgments, variable, llm = NULL, gold = NULL, pooling = c("shared", "per_coder")) {
  pooling <- match.arg(pooling)
  levels <- class_levels[[variable]]
  human <- judgments |>
    dplyr::transmute(sample_id, rater_id = paste0("coder_", coder), rating = .data[[variable]])
  extra <- list()
  if (!is.null(llm)) {
    extra$llm <- llm |>
      dplyr::filter(!is.na(.data[[variable]])) |>
      dplyr::transmute(sample_id, rater_id = "llm", rating = .data[[variable]])
  }
  if (!is.null(gold)) {
    extra$gold <- gold |>
      dplyr::filter(!is.na(.data[[variable]])) |>
      dplyr::transmute(sample_id, rater_id = "gold", rating = .data[[variable]])
  }
  long <- dplyr::bind_rows(c(list(human), extra)) |>
    dplyr::filter(rating %in% levels)
  if (pooling == "shared") long$rater_id[startsWith(long$rater_id, "coder_")] <- "human"
  items <- sort(unique(long$sample_id))
  raters <- c(
    sort(unique(long$rater_id[startsWith(long$rater_id, "coder_") | long$rater_id == "human"])),
    intersect(c("llm", "gold"), long$rater_id)
  )
  long |>
    dplyr::transmute(
      sample_id, rater_id,
      item = match(sample_id, items), rater = match(rater_id, raters), rating = match(rating, levels)
    ) |>
    structure(items = items, raters = raters, levels = levels)
}

# The gold key is a single accepted label; items whose key lists several labels are left out of the anchor.
gold_single_labels <- function(gold_items, judgments) {
  gold_items |>
    dplyr::transmute(
      sample_id,
      news = ifelse(stringr::str_detect(hard_news_gold, "\n"), NA, sub("_news$", "", hard_news_gold)),
      geography = ifelse(stringr::str_detect(geography_gold, "\n"), NA, geography_gold)
    ) |>
    dplyr::semi_join(judgments, by = "sample_id")
}

# rater's default prior puts weight 8 on each row of the confusion matrix with 0.6 on the diagonal; the gold
# rater gets an identity prior strong enough that the data cannot move it.
confusion_prior <- function(n_raters, k, anchor = NULL, strength = 1e4) {
  beta <- array(8 * 0.4 / (k - 1), dim = c(n_raters, k, k))
  for (j in seq_len(n_raters)) diag(beta[j, , ]) <- 8 * 0.6
  if (!is.null(anchor)) {
    beta[anchor, , ] <- 1
    diag(beta[anchor, , ]) <- strength
  }
  beta
}

fit_dawid_skene <- function(long, method = "optim") {
  raters <- attr(long, "raters")
  k <- length(attr(long, "levels"))
  anchor <- match("gold", raters)
  prior <- confusion_prior(length(raters), k, if (is.na(anchor)) NULL else anchor)
  fit <- rater::rater(
    as.data.frame(long[, c("item", "rater", "rating")]),
    rater::dawid_skene(alpha = rep(1, k), beta = prior),
    method = method, verbose = FALSE
  )
  structure(fit, items = attr(long, "items"), raters = raters, levels = attr(long, "levels"))
}

# Posterior class probabilities per item, in columns p_<class>; the not-clear class is named by variable so that
# the news and geography posteriors can sit side by side.
class_posteriors <- function(fit, variable = NULL) {
  probs <- rater::class_probabilities(fit)
  levels <- attr(fit, "levels")
  if (!is.null(variable)) levels[levels == "not_clear"] <- paste0("not_clear_", variable)
  colnames(probs) <- paste0("p_", levels)
  tibble::as_tibble(probs) |> dplyr::mutate(sample_id = attr(fit, "items"), .before = 1)
}

# Confusion matrices: rows are latent classes, columns the rater's answers. Human coders are pooled by averaging
# their matrices weighted by how many items each rated.
confusion_table <- function(fit, long) {
  theta <- rater::point_estimate(fit, pars = "theta")$theta
  levels <- attr(fit, "levels")
  raters <- attr(fit, "raters")
  n_by_rater <- table(factor(long$rater, levels = seq_along(raters)))
  one <- \(j, name) {
    m <- theta[j, , ]
    tibble::tibble(
      rater = name, truth = rep(levels, each = length(levels)), answer = rep(levels, times = length(levels)),
      probability = as.vector(t(m))
    )
  }
  human <- which(startsWith(raters, "coder_") | raters == "human")
  pooled <- Reduce(`+`, lapply(human, \(j) theta[j, , ] * as.numeric(n_by_rater[j]))) / sum(n_by_rater[human])
  out <- list(tibble::tibble(
    rater = "human", truth = rep(levels, each = length(levels)), answer = rep(levels, times = length(levels)),
    probability = as.vector(t(pooled))
  ))
  for (name in intersect(c("llm", "gold"), raters)) out[[name]] <- one(match(name, raters), name)
  dplyr::bind_rows(out)
}

# Model choice by prediction of the gold keys when the gold rater is left out: log-loss of the posterior on the
# gold label and the modal-class accuracy, for each pooling and for the majority label as a degenerate posterior.
compare_measurement_models <- function(judgments, gold, variable, majority_labels) {
  levels <- class_levels[[variable]]
  test <- gold |>
    dplyr::filter(!is.na(.data[[variable]])) |>
    dplyr::transmute(sample_id, truth = .data[[variable]])
  score <- \(post, model) {
    g <- dplyr::inner_join(test, post, by = "sample_id")
    p_truth <- vapply(seq_len(nrow(g)), \(i) g[[paste0("p_", g$truth[i])]][i], numeric(1))
    modal <- levels[max.col(as.matrix(g[, paste0("p_", levels)]))]
    tibble::tibble(
      variable, model,
      n_gold = nrow(g), log_loss = -mean(log(pmax(p_truth, 1e-6))), accuracy = mean(modal == g$truth)
    )
  }
  fits <- lapply(c("shared", "per_coder"), \(pooling) {
    fit <- fit_dawid_skene(ratings_long(judgments, variable, pooling = pooling))
    score(class_posteriors(fit), paste0("dawid_skene_", pooling))
  })
  maj <- majority_labels |> dplyr::transmute(sample_id, label = .data[[variable]])
  for (l in levels) maj[[paste0("p_", l)]] <- as.numeric(dplyr::coalesce(maj$label == l, FALSE))
  last <- paste0("p_", levels[length(levels)])
  maj[[last]] <- maj[[last]] + as.numeric(is.na(maj$label))
  dplyr::bind_rows(c(fits, list(score(maj, "majority"))))
}
