# Public Affairs on the Network Evening News

Gaurav Sood and Daniel Weitzel

[Paper](ms/main.pdf) · [Supporting information](ms/supplement.pdf) · [Data](data/README.md)

## Question and motivation

How much of the story airtime on ABC, CBS, and NBC went to public affairs?
How much went to stories explaining broader social conditions or consequences?
A story can do both. We estimate both shares year by year from abstracts in
the Vanderbilt Television News Archive.

## Data and research design

The Vanderbilt Television News Archive describes every segment of the network
evening news since 1968. We drew 100 segments per year for 1968–2019 with
probability proportional to the archive's recorded duration and had three
crowd coders label each one for news type and geographic focus, with
gold-standard items to screen coders. The archive's duration field is wrong
for 375 of the 5,200 sampled segments (an end clock before the start clock,
wrapped past midnight), so those segments were almost certain to be drawn.
Every estimate therefore weights segments by the inverse of their selection
probability, computed from the full archive and the weights the sampler
used, and the main estimand is the share of airtime. The design describes
network evening news; it does not identify why the shares changed.

## Key findings

The share devoted to public affairs declined over the years with comparable
indexed hours for all three networks (1969–2014). The fitted share fell through
the 1970s and 1980s, leveled off during much of the 1990s, and fell again in
the 2000s. The share of stories describing broader social conditions or
consequences, weighted by airtime, rose through the 1980s and fell from its
high in the 1990s. The dots show individual years. Both panels use the same
stories, those whose abstracts the model could code on both questions.

![Annual shares of story airtime concerning public affairs and developing broader social consequences](figs/definitions_main.png)

The [local slope figure](figs/local_slopes.pdf) shows how fast each share changed when nearby years receive more weight. The three curves use Gaussian bandwidths of 3, 6, and 9 years. At the broadest scale, the estimated public-affairs slope was negative throughout.

The [four annual shares](figs/joint_coverage.png) show where the shift occurred.
Public-affairs coverage declined most among stories whose abstracts recorded
no broader social conditions or consequences. Other subjects could still
receive that kind of treatment. For example, a CBS cotton-market report
explained why higher prices benefited speculators after farmers had already
sold their crops. The paper also checks whether missing labels could reverse
the decline and compares the abstracts with closed captions on both questions.

## How the labels are read

Each sampled segment has three crowd codes, a code from a large language
model (Meta's Muse Spark, contributor tier, under the paper's own coding
scheme), and, for 237 segments, the authors' gold-standard answer. A
Dawid–Skene measurement model gives every segment a posterior probability of
each class; the estimates use those probabilities. Fitted to the crowd codes
alone, with the gold answers held out, this model predicts the authors' codes
better than the majority label (log loss 0.21 against 0.85 for news type, 0.28
against 1.19 for geographic focus; Table SI 4.2). `docs/decisions.csv` records the choice and the
alternatives tried.

The language model has also coded the whole archive (`data/raw/llm_labels.csv.gz`,
written by `llm/annotate.py all`), and the pipeline adds yearly estimates by
prediction-powered inference: the model's share over every segment in a year,
corrected by the sample. `llm/MANIFEST.json` records the prompt hashes, counts and spend.

## Reproduce

```
make restore
make check
```

The manuscript uses XeLaTeX, latexmk, and Biber with the biblatex-apa style.
Run `make manuscript` to build the anonymous article, the [separate title page](ms/title-page.pdf),
and the extended supporting information for the replication repository. The article includes
its own appendix on cable coverage and the caption comparison. It follows the
[Journal of Broadcasting & Electronic Media submission guidelines](https://beaweb.org/jobem-submission-guidelines/).

The analysis uses uv to run the local-slope calculation with incline 2.0.0.
The R scripts generate the numerical macros and tables in `tabs/`.

`make restore` installs the package versions in `renv.lock`. `make check`
rebuilds the analysis and manuscript, lints the R code, and runs the tests.
Use R 4.6. `make ci-docker` runs the checks in the project's standard Rocker
image.

The committed labels are sufficient to reproduce the estimates. Generating
fresh model labels also requires API credentials and the October 2026
two-axis coding rubric. The annotation environment points to the authors'
local copy of that rubric in a sibling `notnews` checkout.

## Files and pipeline

| Path | Contents |
|---|---|
| `data/raw/` | The sampled segments, the Figure Eight judgments, the gold items, and the archive extracts; see [data/README.md](data/README.md) |
| `docs/decisions.csv` | Analysis decisions and the reason for each |
| `docs/citations.csv` | How each cited work was checked |
| `docs/instrument/` | The coding instrument and screenshots of the task |
| `R/` | Reusable source, duration, coding, reliability, measurement, estimation and output functions; the numbered archive extractor described below |
| `llm/` | The language-model coder: the coding scheme as a versioned prompt, the annotator, and its manifest. Needs `uv` and a Muse Spark key; the pipeline uses only its committed outputs |
| `scripts/` | Configuration and numbered execution stages, listed below |
| `data/derived/` | Generated intermediate data; ignored by Git |
| `tabs/` | Generated LaTeX tables, `macros.tex` and `style.tex` |
| `figs/` | Generated figures as PDF and PNG |
| `ms/` | Blinded manuscript, supporting information, separate title page, and LaTeX sources |
| `tests/testthat/` | Unit tests of the coding, duration and reliability rules against hand-worked and textbook examples; reproductions of the earlier draft's counts; design and privacy checks |

### Execution stages

`make analysis` runs `scripts/99_run_all.R`. It loads the configuration and
the named reusable modules in `R/`, then executes stages 01–04 in separate
environments. Stages pass results through files.

| File | Purpose |
|---|---|
| `scripts/00_config.R` | Paths, source hashes, the network domain, periods, labels, colours, `theme_paper()`, figure sizes, and `table_style`. |
| `scripts/01_prepare_data.R` | Verify and read the raw files, label every segment, attach durations and selection probabilities, and save `data/derived/prepared_data.rds`. |
| `scripts/02_estimate.R` | Reliability, gold accuracy, sampling diagnostics, period and yearly shares, and trend models, saved as one list in `data/derived/estimates.rds`. |
| `scripts/03_figures.R` | Read the estimates and write PDF and PNG figures to `figs/`. |
| `scripts/04_tables.R` | Generate LaTeX tables, manuscript numbers, and `tabs/style.tex`. |
| `scripts/99_run_all.R` | Run all stages in order. |

Plot and table defaults live in `00_config.R`. The manuscript applies the
generated `\TableStyle` to each table. Reusable functions stay in the named
`R/` modules so tests can call them directly.

`R/01_extract_archive.R` rebuilds the sampling frame from the archive export,
computes each year's selection-probability parameter, matches the sampled
segments to their archive rows, and writes the small extracts in `data/raw/`;
its header gives the command and the access-restricted download. It is not
loaded by the public analysis or tests, which use the committed extracts.
`make download` and `make extract` run it when the 432 MB export is wanted.

## Changes from the 2020 version

The 2020 scripts could not be run from the repository and several published
numbers were wrong. The rebuilt analysis reproduces the counts of the earlier
draft where its rules were sound and corrects the rest; `docs/decisions.csv`
records each choice.

- The sampler weighted by a duration field that is wrong for 375 sampled segments; estimates are now weighted by inverse selection probabilities and shares of airtime are the main estimand.
- Gold-standard accuracy is 95.2% for news type and 92.1% for geographic focus; the earlier 88.1% and 88.6% scored correct soft-news answers as wrong.
- The 0.38 and 0.29 the earlier draft reported as Krippendorff's α are Fleiss's κ; both are now reported, with pairwise and unanimous agreement.
- The 1970–2014 robustness table is estimated rather than a copy of the main table, and the trend is per decade rather than per standard deviation of year.
- The keyword topic figures and the text classifier, which the paper did not use, are gone.
- Labels come from a measurement model over all coders, a language-model coder, and the gold answers, rather than from majority vote; the majority numbers are kept beside them.
- The main figure shows separate estimates for every year of comparable coverage (1969–2014), with a smooth curve for each coding question. The supplement gives estimates for years with different coverage.
