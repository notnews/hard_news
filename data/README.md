# Data

| File | What it is | Source |
|---|---|---|
| `raw/sample_segments.csv` | The 5,200 sampled segments: 100 per year, 1968–2019, drawn from all channels with probability proportional to the archive's duration field. One row per segment with the archive metadata, the three coders' labels, and the 2020 majority labels | `notnews/notwork_news` as of 2020, `data/final_data.csv`, byte-identical |
| `raw/figure_eight_judgments.csv` | Figure Eight (now Appen) export of every judgment: 15,600 on sampled segments (three per segment) and 14,411 on the 237 gold-standard items | `notnews/notwork_news` as of 2020, `data/coded/sample_coded.csv`, byte-identical |
| `raw/gold_items.csv` | The 237 gold-standard items with their accepted answers | `notnews/notwork_news` as of 2020, `data/gold_standard/sample_questions_gold.csv`, byte-identical |
| `raw/archive_year_totals.csv` | Per year: the size of the sampling frame, the sum of the duration field the sampler weighted by, and the successive-sampling parameter $\theta$ that gives every segment's inclusion probability | Written by `R/01_extract_archive.R` from the archive export |
| `raw/archive_channel_year.csv` | Segments and durations per year, channel and programme type in the frame | Same |
| `raw/archive_matches.csv` | Each sampled segment matched to its archive row, with the archive's duration field, printed clock range, and the duration recomputed from the range | Same |
| `raw/archive_pi_check.csv` | The inclusion-probability formula against a Monte Carlo of the sampler for 1968 and 1995 | Same |
| `raw/archive_programme_days.csv` | Per network-year: broadcast days indexed, median segments and hours per programme-day, and the share of repeated abstracts within a day | Same |
| `raw/archive_segment_times.csv` | Clock times of the regular ABC, CBS and NBC segments, 2009–2014 (archive row, network, day, printed range), for lining caption moments up with the segment on air at the same second | Same |
| `raw/captions_items.csv.gz` | Every Internet Archive TV News Archive item titled ABC World News, CBS Evening News or Weekend News, or NBC Nightly News with a 2010–2021 local air date: identifier, network, station, local air date and start hour, UTC date, title, runtime | Written by `llm/caption_frame.py` (internetarchive search) |
| `raw/captions_excluded.csv` | Items left out of the caption frame, with the reason: not an evening airing, longer than 40 minutes (special coverage), shorter than 25 minutes (incomplete), or no runtime | Same |
| `raw/captions_frame.csv.gz` | The caption sampling frame: one evening airing per network and day, from the station that carries the newscast most often | Same |
| `raw/captions_sample.csv.gz` | 11,520 sampled moments: 320 per network-year in network × year × weekday/weekend strata, systematic in air-date order; the broadcast, the minute and second, and the stratum's recorded minutes per moment (the weight) | Written by `llm/caption_sample.py` (seed 20261030) |
| `raw/captions_codes.csv.gz` | The model's code for each moment from one minute of captions either side: kind (story, headlines, commercial, other), story gist, verbatim excerpt, soft/hard and geography, status, prompt hash and model | Written by `llm/caption_annotate.py all` (Muse Spark, `muse-spark-1.3-contributor`) |
| `raw/archive_frame.csv.gz` | Archive row, year, network, special-program flag, text type, sample ID, sampling weight and duration fields for the analysis. The archive text stays in the restricted extract. | Written by `R/01_extract_archive.R` |
| `raw/archive_extract.sha256` | SHA-256 checksums of the archive extracts | Same |
| `raw/llm_sample_codes.csv` | The LLM's codes for the 5,200 sampled segments under the 2020 coding scheme, with an evidence excerpt and a one-sentence reason per dimension, the prompt hash and the model | Written by `llm/annotate.py sample` (Muse Spark, `muse-spark-1.3-contributor`) |
| `raw/llm_labels.csv.gz` | The LLM's codes for every segment in the sampling frame, labels only, with the prompt hash and the model | Written by `llm/annotate.py all`; `llm/MANIFEST.json` records counts, spend and the prompt hashes |
| `archive/vandy.csv` | Not in the repository. The historical Vanderbilt Television News Archive export (1,119,648 segment abstracts, 1968–2019, 431.8 MB, MD5 `4399295784be824e5c59914a4c0bf343`) | [notnews/vandy_tv_news_abstracts](https://github.com/notnews/vandy_tv_news_abstracts), deposited at [doi:10.7910/DVN/BP2JXU](https://doi.org/10.7910/DVN/BP2JXU) (file 3654192, access restricted) |
| `archive/vandy_2020_2025.jsonl` | Not in the repository. The archive's 2020–May 2025 extension in the same columns (226,594 rows, MD5 `d2d08870e9b52b1007727b4147b39880`), from `vandy_2020_2025_data.tar.gz` in the same deposit (file 13898978). From 2020 the CBS and NBC rows, and from 2024 all rows, are transcript segments with commercials as their own rows; the extractor drops rows titled Commercial, Preview and Introduction, Good Night or Promo and records `text_kind` | Same deposit |

`R/sources.R` checks the three survey files against SHA-256 hashes before
any analysis and the extracts against `raw/archive_extract.sha256`. The
public pipeline and the tests need only the committed files; `make extract`
regenerates the extracts when `archive/vandy.csv` is present.

## Columns worth knowing

- `broadcast_time` in `sample_segments.csv` (and `time` in the judgments file) is the archive's duration field in seconds. It is the weight the 2020 sampler used. For 331 sampled segments it is about 86,000 seconds because the printed end clock precedes the start clock and the archive wrapped the difference past midnight; for 47 more it disagrees with the printed range in other ways. `archive_matches.csv` records the printed range and the recomputed duration.
- `_worker_id` and `id_coder_1..3` are Figure Eight contributor numbers. They identify no one outside the platform; the pipeline replaces them with a dense index and never writes them to `tabs/` or `docs/`.
- Gold answers in `*_gold` columns may list several accepted labels separated by newlines.

No cell in the three 2020 files was changed.
