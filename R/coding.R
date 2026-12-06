# A segment takes the label two or three coders gave it. A not-clear majority and a three-way split both leave
# the segment unlabelled.
majority_label <- function(a, b, c) {
  m <- dplyr::case_when(a == b | a == c ~ a, b == c ~ b, TRUE ~ NA_character_)
  ifelse(!is.na(m) & m == "not_clear", NA_character_, m)
}

unanimous_label <- \(a, b, c) ifelse(a == b & b == c & a != "not_clear", a, NA_character_)

# Gold accuracy counts an answer as correct when it is any of the labels the gold item accepts.
gold_correct <- \(answer, accepted) purrr::map2_lgl(answer, accepted, \(a, s) a %in% s)

# The 2020 scripts scored news gold items as correct only when both the key and the answer were hard news, and
# geography items only when the answer equalled the raw multi-label key. Kept so a test documents the numbers
# the earlier draft reported.
gold_correct_old_rule <- function(answer, gold_raw, variable) {
  if (variable == "news") gold_raw == "hard_news" & answer == "hard_news" else answer == gold_raw
}

# Labels in the sample file use "hard" and "soft"; the platform export uses "hard_news" and "soft_news".
label_news <- \(x) sub("_news$", "", x)
