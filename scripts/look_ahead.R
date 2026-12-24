#!/usr/bin/env Rscript
# Measure look-ahead bias: rerun the macro and composite signals on revised data.
# Usage:
#   Rscript scripts/look_ahead.R [--db PATH] [--params FILE] [--results DIR]

args <- commandArgs(trailingOnly = TRUE)
if (file.exists("R/utils.R")) source("R/utils.R")
maybe_help(
  args,
  "Usage: Rscript scripts/look_ahead.R [--db PATH] [--params FILE] [--results DIR]",
  paste("Backtests three versions of the same signals: first prints as they were known,",
        "revised values on the real release dates, and revised values available at the",
        "end of the month they describe. Writes look_ahead.csv and revisions.csv.",
        sep = "\n  ")
)

opts <- parse_args(args)
root <- project_root()
setwd(root)
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

params <- load_params(if (!is.null(opts$params)) opts$params else "config/params.yml")
db_path <- if (!is.null(opts$db)) opts$db else "data/real.sqlite"
results_dir <- if (!is.null(opts$results)) opts$results else "results"
ensure_dir(results_dir)

con <- db_connect(db_path)
tables <- c("series_meta", "instrument_meta", "observations", "prices")
frames <- stats::setNames(lapply(tables, function(t) {
  db_query(con, paste("SELECT * FROM", t))
}), tables)
DBI::dbDisconnect(con)
prices <- frames$prices
prices$obs_date <- as.Date(prices$obs_date)

versions <- list(
  as_published = frames$observations,
  revised_values = revised_observations(frames$observations, "release"),
  revised_and_early = revised_observations(frames$observations, "period_end")
)

runs <- lapply(versions, function(observations) {
  mem <- db_connect(":memory:")
  on.exit(DBI::dbDisconnect(mem))
  db_init(mem, "sql/schema.sql")
  swapped <- frames
  swapped$observations <- observations
  ingest_frames(mem, swapped)
  signals <- build_signals(mem, prices, frames$instrument_meta, params,
                           as.Date(params$as_of))
  lapply(stats::setNames(nm = c("macro_surprise", "composite")), function(nm) {
    list(signal = signals[[nm]],
         pnl = run_backtest(signals[[nm]], prices, params, frames$instrument_meta, nm))
  })
})

rows <- list()
for (nm in c("macro_surprise", "composite")) {
  baseline <- runs$as_published[[nm]]
  for (version in names(runs)) {
    run <- runs[[version]][[nm]]
    net <- sharpe_interval(run$pnl$net_pnl)
    gain <- sharpe_interval(run$pnl$net_pnl, versus = baseline$pnl$net_pnl)
    rows[[length(rows) + 1]] <- data.frame(
      signal_name = nm, data = version,
      net_sharpe = net$estimate, sharpe_lower = net$lower, sharpe_upper = net$upper,
      gain = gain$estimate, gain_lower = gain$lower, gain_upper = gain$upper,
      zscore_correlation = stats::cor(run$signal$zscore, baseline$signal$zscore,
                                      use = "complete.obs")
    )
  }
}
look_ahead <- do.call(rbind, rows)
revisions <- revision_summary(frames$observations, frames$series_meta)
readr::write_csv(look_ahead, file.path(results_dir, "look_ahead.csv"))
readr::write_csv(revisions, file.path(results_dir, "revisions.csv"))
print(look_ahead, digits = 3, row.names = FALSE)
print(revisions, digits = 3, row.names = FALSE)
