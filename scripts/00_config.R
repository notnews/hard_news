project_root <- rprojroot::find_root(rprojroot::has_file("DESCRIPTION"))
project_file <- function(...) file.path(project_root, ...)
raw_dir <- project_file("data", "raw")
derived_dir <- project_file("data", "derived")
table_dir <- project_file("tabs")
figure_dir <- project_file("figs")
prepared_data_file <- file.path(derived_dir, "prepared_data.rds")
estimates_file <- file.path(derived_dir, "estimates.rds")
definitions_file <- file.path(derived_dir, "definitions.rds")
extension_file <- file.path(derived_dir, "extension.rds")
captions_file <- file.path(derived_dir, "captions.rds")
figure_sizes <- list(
  shares = c(width = 6.5, height = 7.5), shares_segment = c(width = 6.5, height = 7.5),
  shares_full = c(width = 6.5, height = 7.5), shares_channels = c(width = 6.5, height = 7.5),
  definitions = c(width = 6.5, height = 4.5), definitions_status = c(width = 6.5, height = 4),
  joint_coverage = c(width = 6.5, height = 4.5),
  definitions_main = c(width = 6.5, height = 4),
  extension = c(width = 6.5, height = 5.5), extension_kinds = c(width = 6.5, height = 5.5),
  captions = c(width = 6.5, height = 5.5),
  channels = c(width = 6.5, height = 4),
  archive = c(width = 6.5, height = 5), durations = c(width = 6.5, height = 3.8)
)
figure_dpi <- 180
year_breaks <- seq(1970, 2020, 10)
reference_colour <- "grey60"
table_style <- list(font_size = "normalsize", column_padding = "6pt", row_stretch = 1)
# Decimal places for every kind of number, in the tables and in the numbers quoted in the text: shares and their
# changes are in percentage points, confusion-matrix cells in percent, reliability coefficients, log losses and
# inclusion probabilities as they are.
precision <- list(share = 1, probability = 0, statistic = 2, ratio = 1)
options(modelsummary_factory_latex = "kableExtra", modelsummary_factory_latex_tabular = "kableExtra")

raw_files <- c(
  sample_segments.csv = "740dae60aae3deaaf0cd5d6483d2c3dd73a5a7de13d34c8e982980917919116b",
  figure_eight_judgments.csv = "4d25f512930c59e4d8c675b96948a62e84582e279521b92399d6a38f05010339",
  gold_items.csv = "8da9f88f5e4ffad053c8d240656bf37cbd5e6712a5d86e1526c0e86369053618",
  llm_sample_codes_notnews.csv = "f3608c3029cbd5504b9d25ca37000d2e0a77cd7beb1e2f30caa29439f0c9e569"
)
extract_hash_file <- "archive_extract.sha256"

networks <- c("ABC", "CBS", "NBC")
sample_per_year <- 100
first_year <- 1968
last_year <- 2019
period_breaks <- c(1968, 1978, 1988, 1998, 2008, 2020)
coverage_reference <- c(1970, 2014)
coverage_band <- c(0.6, 1.5)
interior_anchors <- c(1980, 1990, 2000, 2010)
# The year of the external content analysis the results are compared with (Curran et al. 2009; Iyengar et al. 2010).
benchmark_year <- 2007
calibration_replicates <- 500
extension_years <- 2020:2025
# After the sample ends the model's share is corrected by its error rates on the sample years closest in time.
calibration_years <- 2005:2019
# The correction is checked out of time: rates from the first window applied to the second, year by year.
validation_windows <- list(calibrate = 1995:2009, test = 2010:2019)
drift_periods <- list(1969:1991, 1992:2004, 2005:2019)
# The captions replication: the years sampled, the years it overlaps the paper's estimates, and the rule, fixed
# before the full run, for calling the two consistent (pooled gap within the tolerance for soft and local news).
caption_years <- 2010:2021
caption_overlap_years <- 2010:2014
caption_tolerance <- 0.03
# Moments this close (seconds) to a Vanderbilt segment's edge are left out of the story-level comparison.
caption_min_edge <- 20
spline_df <- 4
spline_df_sensitivity <- c(3, 6)
locpoly_bandwidth <- 5
max_duration <- 10800

news_levels <- c("hard", "soft", "not_clear")
geography_levels <- c("local", "national", "international", "not_clear")
outcome_labels <- c(soft = "Soft news", local = "Local", national = "National", international = "International")
channel_labels <- c(ABC = "ABC", CBS = "CBS", NBC = "NBC")
estimand_labels <- c(airtime = "Share of airtime", segment = "Share of segments")
estimand_colours <- c(airtime = "#08519C", segment = "grey45")
method_labels <- c(posterior = "Measurement model", majority = "Majority label")
balance_labels <- c(pooled = "Archive composition", balanced = "Networks weighted equally")
definition_colours <- c(
  "Soft news, from the model's codes alone" = "#2C7FB8",
  "Soft news, as in the paper" = "#08519C",
  "Soft news, as in the paper, on the abstracts the rubric coded" = "#6BAED6",
  "Not about public affairs" = "#C7641E", "Neither public affairs nor social consequences" = "#B2182B",
  "Does not develop social consequences" = "#6A3D9A", "One of the two but not both" = "grey40",
  "Could not be coded" = "grey70"
)
method_colours <- c(posterior = "#08519C", majority = "grey45")
channel_colours <- c(ABC = "#08519C", CBS = "grey20", NBC = "grey60")
duration_class_labels <- c(
  exact = "Field equals printed range", plus_12h = "Field adds 12 hours",
  wrapped = "End clock before start: field wrapped past midnight",
  offset = "Field exceeds the printed range by 23 h 6 min",
  other = "Range of several hours, zero length, or 54 min apart",
  no_times = "No printed range (specials)"
)
theme_paper <- function() {
  ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold"),
      plot.caption = ggplot2::element_text(hjust = 0),
      plot.title.position = "plot",
      legend.position = "bottom"
    )
}
