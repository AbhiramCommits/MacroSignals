# Real data from FRED and ALFRED, through their public CSV downloads (no API key).
#
# Macro series come from ALFRED as full vintages: the series exactly as it stood on
# each publication date. Market series come from FRED. Responses are cached under
# data/fred/ and are not committed, because some series belong to third parties.

fred_csv_url <- "https://fred.stlouisfed.org/graph/fredgraph.csv"
alfred_csv_url <- "https://alfred.stlouisfed.org/graph/alfredgraph.csv"
alfred_vintage_url <- "https://alfred.stlouisfed.org/series/downloaddata"

# ALFRED returns at most this many vintages per request and drops the rest.
alfred_chunk <- 12L

# change = TRUE stores the month-on-month change, computed within each vintage.
real_macro_series <- function() {
  data.frame(
    series_id = c("US_CPI", "US_PAYROLLS", "US_INDPRO", "EA_CPI", "JP_INDPRO"),
    source_id = c("CPIAUCSL", "PAYEMS", "INDPRO", "CP0000EZ19M086NEST",
                  "JPNPROINDMISMEI"),
    name = c("US CPI, all items", "US nonfarm payroll change",
             "US industrial production", "Euro area HICP, all items",
             "Japan industrial production"),
    country = c("US", "US", "US", "EA", "JP"),
    unit = c("index", "thousand_persons", "index", "index", "index"),
    change = c(FALSE, TRUE, FALSE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
}

real_instruments <- function() {
  fx <- function(id, src, base, quote, us, ea, jp) {
    data.frame(instrument_id = id, source_id = src, name = paste0(id, " spot"),
               asset_class = "FX", country = base, quote_ccy = quote,
               us_weight = us, ea_weight = ea, jp_weight = jp)
  }
  other <- function(id, src, name, class, country, us, jp) {
    data.frame(instrument_id = id, source_id = src, name = name,
               asset_class = class, country = country, quote_ccy = country,
               us_weight = us, ea_weight = 0, jp_weight = jp)
  }
  out <- rbind(
    fx("EURUSD", "DEXUSEU", "EA", "US", -0.5, 0.5, 0),
    fx("GBPUSD", "DEXUSUK", "GB", "US", -0.5, 0, 0),
    fx("AUDUSD", "DEXUSAL", "AU", "US", -0.5, 0, 0),
    fx("NZDUSD", "DEXUSNZ", "NZ", "US", -0.5, 0, 0),
    fx("USDJPY", "DEXJPUS", "US", "JP", 0.5, 0, -0.5),
    fx("USDCAD", "DEXCAUS", "US", "CA", 0.5, 0, 0),
    fx("USDCHF", "DEXSZUS", "US", "CH", 0.5, 0, 0),
    fx("USDSEK", "DEXSDUS", "US", "SE", 0.5, 0, 0),
    other("UST2Y", "DGS2", "US 2y Treasury, from par yields", "Rates", "US", -1, 0),
    other("UST5Y", "DGS5", "US 5y Treasury, from par yields", "Rates", "US", -1, 0),
    other("UST10Y", "DGS10", "US 10y Treasury, from par yields", "Rates", "US", -1, 0),
    other("NASDAQ", "NASDAQCOM", "Nasdaq Composite price index", "Equity", "US", 1, 0),
    other("NIKKEI", "NIKKEI225", "Nikkei 225 price index", "Equity", "JP", 0, 1)
  )
  out$return_sign <- 1L
  out
}

short_rate_ids <- c(
  US = "IR3TIB01USM156N", EA = "IR3TIB01EZM156N", GB = "IR3TIB01GBM156N",
  AU = "IR3TIB01AUM156N", NZ = "IR3TIB01NZM156N", JP = "IR3TIB01JPM156N",
  CA = "IR3TIB01CAM156N", CH = "IR3TIB01CHM156N", SE = "IR3TIB01SEM156N"
)

#' Download every URL that is not cached yet, four at a time.
#'
#' This calls the curl program: the library behind R's curl package can't talk to the
#' FRED servers on macOS.
download_cached <- function(urls, paths) {
  needed <- !file.exists(paths) & !duplicated(paths)
  if (!any(needed)) return(invisible(paths))
  for (dir in unique(dirname(paths))) ensure_dir(dir)
  parts <- paste0(paths, ".part")
  config <- tempfile()
  on.exit(unlink(config))
  writeLines(sprintf('url = "%s"\noutput = "%s"', urls[needed], parts[needed]), config)
  system2("curl", c("--silent", "--show-error", "--fail", "--remove-on-error", "--parallel",
                    "--parallel-max", "4", "--retry", "4", "--max-time", "180",
                    "--config", shQuote(config)))
  arrived <- needed & file.exists(parts) & file.size(parts) > 0
  file.rename(parts[arrived], paths[arrived])
  if (any(needed & !arrived)) {
    stop(sum(needed & !arrived), " of ", sum(needed),
         " FRED downloads failed. Run the command again to fetch the rest.", call. = FALSE)
  }
  invisible(paths)
}

make_url <- function(base, query) {
  paste0(base, "?", paste(names(query), unlist(query), sep = "=", collapse = "&"))
}

read_fred_csv <- function(path) {
  out <- utils::read.csv(path, na.strings = c(".", ""), stringsAsFactors = FALSE)
  if (!identical(names(out)[[1]], "observation_date")) {
    stop("Unexpected FRED response in ", path, call. = FALSE)
  }
  out$observation_date <- as.Date(out$observation_date)
  out
}

#' One FRED series as it stands today: columns obs_date and value.
fetch_fred_series <- function(source_id, start, end, cache = "data/fred") {
  path <- file.path(cache, sprintf("%s_%s_%s.csv", source_id, start, end))
  download_cached(make_url(fred_csv_url, list(id = source_id, cosd = start, coed = end)),
                  path)
  raw <- read_fred_csv(path)
  data.frame(obs_date = raw$observation_date, value = as.numeric(raw[[2]]))
}

#' Every date on which ALFRED recorded a new vintage of a series.
alfred_vintage_dates <- function(source_id, cache = "data/fred") {
  path <- file.path(cache, paste0(source_id, "_vintages.html"))
  download_cached(make_url(alfred_vintage_url, list(seid = source_id)), path)
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  block <- regmatches(html, regexpr(
    '(?s)<select id="form_selected_vintage_dates".*?</select>', html, perl = TRUE
  ))
  if (length(block) == 0) {
    stop("No vintage list on the ALFRED page for ", source_id, call. = FALSE)
  }
  hits <- regmatches(block, gregexpr('value="[0-9]{4}-[0-9]{2}-[0-9]{2}"', block))[[1]]
  sort(unique(as.Date(gsub('value="|"', "", hits))))
}

vintage_chunk <- function(source_id, vintages, obs_start, end, cache) {
  n <- length(vintages)
  list(
    vintages = vintages,
    path = file.path(cache, sprintf("%s_from%s_%s_%s_%d.csv", source_id, obs_start,
                                    vintages[[1]], vintages[[n]], n)),
    url = make_url(alfred_csv_url, list(
      id = paste(rep(source_id, n), collapse = ","),
      vintage_date = paste(vintages, collapse = ","),
      cosd = paste(rep(obs_start, n), collapse = ","),
      coed = paste(rep(end, n), collapse = ",")
    ))
  )
}

read_vintage_chunk <- function(chunk) {
  raw <- read_fred_csv(chunk$path)
  found <- as.Date(sub(".*_", "", names(raw)[-1]), format = "%Y%m%d")
  if (!identical(as.character(found), chunk$vintages)) {
    stop("ALFRED did not return the vintages requested in ", chunk$path, call. = FALSE)
  }
  raw
}

month_end <- function(date) {
  first <- as.Date(format(date, "%Y-%m-01"))
  as.Date(format(first + 32, "%Y-%m-01")) - 1
}

#' Collapse whole-series vintages into rows for the vintage store.
#'
#' @param vintages Named list of data frames (obs_date, value), one per vintage date.
#' @param change Store the change from the previous month, taken within each vintage.
#' @return One row for each time an observation first appeared or was revised.
vintage_rows <- function(series_id, vintages, change = FALSE) {
  vintages <- vintages[order(as.Date(names(vintages)))]
  last <- numeric(0)
  count <- integer(0)
  out <- vector("list", length(vintages))
  for (i in seq_along(vintages)) {
    v <- vintages[[i]]
    v <- v[order(v$obs_date), ]
    if (change) v$value <- c(NA, diff(v$value))
    v <- v[is.finite(v$value), ]
    if (nrow(v) == 0) next
    key <- as.character(month_end(v$obs_date))
    old <- last[key]
    is_new <- is.na(old) | abs(v$value - old) > 1e-9
    if (!any(is_new)) next
    k <- key[is_new]
    seen <- count[k]
    count[k] <- ifelse(is.na(seen), 0L, seen + 1L)
    last[k] <- v$value[is_new]
    out[[i]] <- data.frame(
      series_id = series_id, obs_date = k, vintage_date = names(vintages)[[i]],
      value = v$value[is_new], revision_no = as.integer(count[k]),
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, out)
  row.names(out) <- NULL
  out
}

#' Price index of a par bond held at constant maturity, from daily par yields (%).
bond_price_index <- function(yield, maturity) {
  y <- yield / 100
  modified <- (1 - (1 + y / 2)^(-2 * maturity)) / y
  dy <- c(0, diff(y))
  prev <- c(modified[[1]], modified[-length(modified)])
  convexity <- prev^2 + prev / 2
  100 * cumprod(1 - prev * dy + 0.5 * convexity * dy^2)
}

#' Carry the last value forward on to the trading calendar.
fill_forward <- function(series, dates) {
  series <- series[is.finite(series$value), ]
  idx <- findInterval(dates, series$obs_date)
  if (any(idx == 0)) stop("Series starts after the calendar.", call. = FALSE)
  series$value[idx]
}

#' Monthly rates are averages published the month after, so each date uses the
#' rate of the month before it. One missing month is bridged with the month before
#' (the US rate has no April 2020 value); a longer gap is an error.
lagged_monthly <- function(series, dates) {
  series <- series[is.finite(series$value), ]
  previous <- as.Date(format(as.Date(format(dates, "%Y-%m-01")) - 1, "%Y-%m-01"))
  idx <- findInterval(previous, series$obs_date)
  if (any(idx == 0) || any(previous - series$obs_date[pmax(idx, 1)] > 31)) {
    stop("A short rate is missing for part of the sample.", call. = FALSE)
  }
  series$value[idx]
}

fetch_real_macro <- function(params, cache = "data/fred") {
  specs <- real_macro_series()
  start <- as.Date(params$start_date)
  end <- as.Date(params$as_of)
  chunks <- lapply(specs$source_id, function(id) {
    dates <- alfred_vintage_dates(id, cache)
    # Keep the vintage in force at the start, then every later one up to as_of.
    dates <- dates[dates <= end & dates >= max(c(dates[dates <= start], min(dates)))]
    lapply(split(as.character(dates), ceiling(seq_along(dates) / alfred_chunk)),
           function(v) vintage_chunk(id, v, params$macro_start, params$as_of, cache))
  })
  all_chunks <- unlist(chunks, recursive = FALSE)
  download_cached(vapply(all_chunks, `[[`, "", "url"),
                  vapply(all_chunks, `[[`, "", "path"))

  observations <- lapply(seq_len(nrow(specs)), function(i) {
    vintages <- list()
    for (chunk in chunks[[i]]) {
      raw <- read_vintage_chunk(chunk)
      for (k in seq_along(chunk$vintages)) {
        vintages[[chunk$vintages[[k]]]] <- data.frame(
          obs_date = raw$observation_date, value = as.numeric(raw[[k + 1]])
        )
      }
    }
    vintage_rows(specs$series_id[[i]], vintages, specs$change[[i]])
  })
  observations <- do.call(rbind, observations)

  # A series' first vintage covers years of history, so it says nothing about lags.
  opening <- tapply(observations$vintage_date, observations$series_id, min)
  first <- observations[observations$revision_no == 0 &
                          observations$vintage_date > opening[observations$series_id], ]
  lag <- as.numeric(as.Date(first$vintage_date) - as.Date(first$obs_date))
  lag <- tapply(lag, first$series_id, stats::median)
  meta <- data.frame(
    series_id = specs$series_id, name = specs$name, asset_class = "Macro",
    country = specs$country, frequency = "monthly", unit = specs$unit,
    source = paste0("ALFRED:", specs$source_id),
    publish_lag_days = as.integer(lag[specs$series_id]), stringsAsFactors = FALSE
  )
  list(series_meta = meta, observations = observations)
}

fetch_real_prices <- function(params, cache = "data/fred") {
  start <- as.character(as.Date(params$start_date) - 60)
  end <- as.character(params$as_of)
  dates <- business_days(params$start_date, params$as_of)
  instruments <- real_instruments()
  rates <- lapply(short_rate_ids, function(id) {
    lagged_monthly(fetch_fred_series(id, start, end, cache), dates)
  })
  bill <- fill_forward(fetch_fred_series("DGS3MO", start, end, cache), dates)

  panels <- lapply(seq_len(nrow(instruments)), function(i) {
    inst <- instruments[i, ]
    level <- fill_forward(fetch_fred_series(inst$source_id, start, end, cache), dates)
    if (inst$asset_class == "FX") {
      px <- level
      carry <- 100 * (rates[[inst$country]] - rates[[inst$quote_ccy]])
    } else if (inst$asset_class == "Rates") {
      px <- bond_price_index(level, as.numeric(gsub("\\D", "", inst$instrument_id)))
      carry <- 100 * (level - bill)
    } else {
      # FRED has no dividend yields, so equities have no carry signal.
      px <- level
      carry <- NA_real_
    }
    data.frame(instrument_id = inst$instrument_id, obs_date = as.character(dates),
               px_last = px, carry_bp = carry, stringsAsFactors = FALSE)
  })
  instruments$source_id <- NULL
  list(instrument_meta = instruments, prices = do.call(rbind, panels))
}

#' The whole real universe, shaped like the fixtures.
fetch_real_universe <- function(params, cache = "data/fred") {
  c(fetch_real_macro(params, cache), fetch_real_prices(params, cache))
}
