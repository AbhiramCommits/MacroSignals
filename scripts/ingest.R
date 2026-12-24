#!/usr/bin/env Rscript
# Build the SQLite vintage store from ALFRED/FRED (default) or the test fixtures.
# Usage:
#   Rscript scripts/ingest.R [--source real|fixture] [--db PATH] [--params FILE] [--fixtures DIR]
#   Rscript scripts/ingest.R --help

args <- commandArgs(trailingOnly = TRUE)
if (file.exists("R/utils.R")) source("R/utils.R")
maybe_help(
  args,
  "Usage: Rscript scripts/ingest.R [--source real|fixture] [--db PATH] [--params FILE] [--fixtures DIR]",
  paste("real     ALFRED macro vintages and FRED market series (default, no API key)",
        "fixture  synthetic test data in inst/fixtures",
        "The database is rebuilt from scratch on every run.", sep = "\n  ")
)

opts <- parse_args(args)
root <- project_root()
setwd(root)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

source_mode <- if (!is.null(opts$source)) opts$source else "real"
if (!source_mode %in% c("real", "fixture")) {
  stop("--source must be 'real' or 'fixture'.", call. = FALSE)
}

db_path <- if (!is.null(opts$db)) opts$db else paste0("data/", source_mode, ".sqlite")
fixtures_dir <- if (!is.null(opts$fixtures)) opts$fixtures else "inst/fixtures"
params <- load_params(if (!is.null(opts$params)) opts$params else "config/params.yml")

if (file.exists(db_path)) {
  unlink(db_path)
  cat("Removed existing database:", db_path, "\n")
}
ensure_dir(dirname(db_path))

if (source_mode == "real") {
  cat("Reading ALFRED vintages and FRED market series (cached in data/fred)...\n")
  frames <- fetch_real_universe(params)
} else {
  frames <- read_fixture_dir(fixtures_dir)
}

con <- db_connect(db_path)
on.exit(DBI::dbDisconnect(con), add = TRUE)
db_init(con, "sql/schema.sql")

counts_written <- ingest_frames(con, frames, source = source_mode)

counts <- db_table_counts(con)
cat("\nIngested source:", source_mode, "->", db_path, "\n")
print(counts, row.names = FALSE)

required_nonzero <- c("series_meta", "observations", "prices")
bad <- counts[counts$table %in% required_nonzero & counts$rows == 0, ]
if (nrow(bad) > 0) {
  stop("Ingestion produced zero rows for: ",
       paste(bad$table, collapse = ", "), call. = FALSE)
}

cat("\nDate range: ", as.character(min(frames$prices$obs_date)), " to ",
    as.character(max(frames$prices$obs_date)), "\n", sep = "")
cat("Instruments:", nrow(frames$instrument_meta),
    "| macro series:", nrow(frames$series_meta),
    "| observations:", nrow(frames$observations),
    "| prices:", nrow(frames$prices), "\n")
