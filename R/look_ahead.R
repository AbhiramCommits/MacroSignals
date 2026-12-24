# How much a backtest gains from data nobody had at the time.

#' Replace the vintage store's history with its final values.
#'
#' timing = "release": each month keeps its real first publication date but shows
#'   the value as revised by the end of the sample.
#' timing = "period_end": the revised value is also available on the last day of the
#'   month it describes, before it was published. This is what joining a downloaded
#'   series on its reference date does.
#' Months that were already in a series' first recorded vintage keep that vintage's
#' date, so all versions cover the same series over the same dates.
revised_observations <- function(observations, timing = c("release", "period_end")) {
  timing <- match.arg(timing)
  o <- observations[order(observations$series_id, observations$obs_date,
                          observations$vintage_date), ]
  key <- paste(o$series_id, o$obs_date)
  first <- o[!duplicated(key), ]
  last <- o[!duplicated(key, fromLast = TRUE), ]
  first$value <- last$value
  first$revision_no <- 0L
  if (timing == "period_end") {
    opening <- tapply(o$vintage_date, o$series_id, min)[first$series_id]
    later <- first$vintage_date > opening
    first$vintage_date[later] <- pmax(first$obs_date, opening)[later]
  }
  row.names(first) <- NULL
  first
}

# The value of each month in `months` as it stood on the matching date in `dates`.
value_on <- function(d, months, dates) {
  mapply(function(m, on) {
    seen <- d[d$obs_date == m & d$vintage_date <= on, ]
    if (nrow(seen) == 0) NA_real_ else seen$value[[which.max(as.Date(seen$vintage_date))]]
  }, months, dates, USE.NAMES = FALSE)
}

#' Size of the revisions between the first print and the final value.
#'
#' Index series are compared as 12-month changes in percent, because statistics
#' offices also move an index to a new base year, which isn't news.
revision_summary <- function(observations, series_meta) {
  out <- lapply(split(observations, observations$series_id), function(d) {
    first <- d[d$revision_no == 0, ]
    # Months inside the opening vintage were not first prints.
    first <- first[first$vintage_date > min(d$vintage_date), ]
    end <- rep(max(d$vintage_date), nrow(first))
    printed <- first$value
    final <- value_on(d, first$obs_date, end)
    index <- series_meta$unit[series_meta$series_id == d$series_id[[1]]] == "index"
    if (index) {
      year_ago <- as.POSIXlt(as.Date(first$obs_date) - 15)
      year_ago$year <- year_ago$year - 1L
      year_ago <- as.character(month_end(as.Date(year_ago)))
      printed <- 100 * (printed / value_on(d, year_ago, first$vintage_date) - 1)
      final <- 100 * (final / value_on(d, year_ago, end) - 1)
    }
    change <- (final - printed)[is.finite(final - printed)]
    data.frame(
      series_id = d$series_id[[1]],
      measure = if (index) "12-month change, %" else "level",
      first_vintage = min(d$vintage_date),
      vintages = length(unique(d$vintage_date)), months = length(change),
      mean_abs_revision = mean(abs(change)), max_abs_revision = max(abs(change)),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}
