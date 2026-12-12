verify_sources()
check_extract_hashes()
judgments <- read_judgments()
gold_items <- read_gold_items()
llm_sample <- read_llm_sample()
prepared <- list(
  segments = prepare_segments(
    read_segments(), judgments, read_archive_totals(), read_archive_matches(), llm_sample, gold_items
  ),
  llm_sample = llm_sample,
  llm_labels = read_llm_labels(),
  frame = read_frame(),
  judgments = judgments,
  gold = read_gold_judgments(),
  gold_items = gold_items,
  totals = read_archive_totals(),
  channel_year = read_archive_channel_year(),
  matches = read_archive_matches(),
  pi_check = read_extract("archive_pi_check.csv")
)
saveRDS(prepared, prepared_data_file)
