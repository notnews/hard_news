source("scripts/00_config.R")
modules <- c(
  "sources.R", "durations.R", "coding.R", "reliability.R", "measurement.R", "analysis.R", "definitions.R",
  "extension.R", "captions.R", "paper.R"
)
for (module in modules) {
  source(project_file("R", module))
}
for (path in c(derived_dir, table_dir, figure_dir)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}
stages <- c(
  "01_prepare_data.R", "02_estimate.R", "03_figures.R", "04_tables.R", "05_definitions.R", "06_extension.R",
  "07_captions.R", "09_joint_coverage.R"
)
for (stage in stages) {
  sys.source(project_file("scripts", stage), envir = new.env(parent = globalenv()))
}
