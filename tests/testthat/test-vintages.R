vintage <- function(...) {
  v <- c(...)
  data.frame(obs_date = as.Date(names(v)), value = unname(v))
}

test_that("vintage_rows keeps first prints and real revisions only", {
  rows <- vintage_rows("X", list(
    "2020-02-10" = vintage("2020-01-01" = 100),
    "2020-03-10" = vintage("2020-01-01" = 101, "2020-02-01" = 102),
    "2020-04-10" = vintage("2020-01-01" = 101, "2020-02-01" = 102, "2020-03-01" = 99)
  ))
  expect_equal(rows$obs_date, c("2020-01-31", "2020-01-31", "2020-02-29", "2020-03-31"))
  expect_equal(rows$value, c(100, 101, 102, 99))
  expect_equal(rows$revision_no, c(0, 1, 0, 0))
})

test_that("changes are taken within a vintage, never across two", {
  rows <- vintage_rows("X", list(
    "2020-03-06" = vintage("2020-01-01" = 100, "2020-02-01" = 110),
    # The whole level is revised up by 50, but the change is not revised.
    "2020-04-03" = vintage("2020-01-01" = 150, "2020-02-01" = 160, "2020-03-01" = 165)
  ), change = TRUE)
  expect_equal(rows$value, c(10, 5))
  expect_equal(rows$vintage_date, c("2020-03-06", "2020-04-03"))
})

test_that("revised_observations uses final values and only then moves dates", {
  obs <- data.frame(
    series_id = "X", obs_date = c("2020-01-31", "2020-01-31", "2020-02-29"),
    vintage_date = c("2020-02-10", "2020-05-01", "2020-03-10"),
    value = c(1, 2, 3), revision_no = c(0L, 1L, 0L)
  )
  release <- revised_observations(obs, "release")
  expect_equal(release$value, c(2, 3))
  expect_equal(release$vintage_date, c("2020-02-10", "2020-03-10"))
  early <- revised_observations(obs, "period_end")
  expect_equal(early$value, c(2, 3))
  # January was in the opening vintage; February moves up to its month end.
  expect_equal(early$vintage_date, c("2020-02-10", "2020-02-29"))
})

test_that("monthly rates are used only from the following month", {
  rates <- data.frame(obs_date = as.Date(c("2020-01-01", "2020-02-01")), value = c(1, 2))
  expect_equal(lagged_monthly(rates, as.Date(c("2020-02-03", "2020-02-28", "2020-03-02"))),
               c(1, 1, 2))
  expect_error(lagged_monthly(rates, as.Date("2020-05-01")), "missing")
})

test_that("bond prices fall by duration when yields rise", {
  px <- bond_price_index(c(4, 4.1), 10)
  exact <- function(y) sum(2 / (1 + y / 2)^(1:20)) + 100 / (1 + y / 2)^20
  expect_equal(px[[2]] / px[[1]], exact(0.041) / exact(0.04), tolerance = 1e-4)
})

test_that("instruments without carry data are left out of the carry signal", {
  dates <- business_days("2020-01-01", "2020-01-31")
  prices <- expand.grid(obs_date = dates, instrument_id = c("A", "B", "C"),
                        stringsAsFactors = FALSE)
  prices$px_last <- 100
  prices$carry_bp <- c(A = 100, B = -50, C = NA)[prices$instrument_id]
  params <- list(carry = list(smoothing = 5), zscore = list(winsor_level = 0))
  signal <- signal_carry(prices, params, max(dates))
  expect_true(is.na(signal$zscore[signal$instrument_id == "C"]))
  expect_true(all(is.finite(signal$zscore[signal$instrument_id != "C"])))
  expect_false(anyNA(daily_returns(prices)$ret))
})

test_that("reviewed outliers warn and all others still block", {
  h <- ms_new_db(file.path(MS_ROOT, "inst", "fixtures", "broken"))
  on.exit(ms_close_db(h))
  params <- load_params(file.path(MS_ROOT, "config", "fixture.yml"))
  severity <- function(reviewed) {
    params$validation$reviewed_outliers <- reviewed
    d <- validate_universe(h$con, as.Date("2026-11-13"), params)$details
    d$severity[d$check_name == "zscore_outlier"]
  }
  expect_equal(severity(NULL), "fail")
  range <- list(from = "2018-01-01", to = "2027-12-31")
  expect_equal(severity(list(c(series = "US_PMI", range))), "warn")
  expect_equal(severity(list(c(series = "US_CPI", range))), "fail")
})

test_that("bootstrap intervals cover the estimate and pair equal series exactly", {
  set.seed(3)
  x <- stats::rnorm(1000, 0.0005, 0.01)
  ci <- sharpe_interval(x, draws = 200)
  expect_lt(ci$lower, ci$estimate)
  expect_gt(ci$upper, ci$estimate)
  same <- sharpe_interval(x, versus = x, draws = 200)
  expect_equal(unlist(same, use.names = FALSE), c(0, 0, 0))
})

test_that("re-basing an index does not count as a revision", {
  months <- as.character(month_end(seq(as.Date("2019-01-01"), by = "month", length.out = 14)))
  level <- setNames(100 + seq_along(months), sub("..$", "01", months))
  rows <- vintage_rows("X", list(
    "2020-02-10" = do.call(vintage, as.list(level[1:13])),
    "2020-03-10" = do.call(vintage, as.list(level)),
    "2020-04-10" = do.call(vintage, as.list(level * 2))
  ))
  out <- revision_summary(rows, data.frame(series_id = "X", unit = "index"))
  expect_equal(out$months, 1)
  expect_equal(out$max_abs_revision, 0)
})
