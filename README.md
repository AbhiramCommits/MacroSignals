# MacroSignals

A macro research pipeline that only sees data as it was published. Every macro number is stored with its publication
date, so a backtest can't use a revision before it existed. On top of that sit carry, momentum and macro-surprise
signals, a long/short backtest with costs, an HTML report and an Excel workbook with VBA refresh macros.

R 4.6 and SQLite. The results use real data from FRED and ALFRED, January 2004 to June 2023, with signals from 2005.

## Results

### The signals don't work on this data

Net of 5 bp one-way costs (`results/metrics.csv`, `results/sharpe_intervals.csv`):

| Signal | Ann. return | Ann. vol | Net Sharpe | 95% interval | Max drawdown | Ann. turnover |
|---|---:|---:|---:|---:|---:|---:|
| Carry | -0.15% | 6.0% | 0.01 | -0.44 to 0.46 | -30.3% | 1.4x |
| Momentum | 0.94% | 6.4% | 0.18 | -0.26 to 0.62 | -15.5% | 9.7x |
| Macro surprise | -0.49% | 5.1% | -0.07 | -0.48 to 0.33 | -20.1% | 5.4x |
| Composite | 1.03% | 5.2% | 0.22 | -0.19 to 0.64 | -12.5% | 6.9x |

Every interval includes zero, so none of these signals has a proven edge. Costs aren't the reason: with no costs the
composite's Sharpe is 0.29. The intervals come from a 21-day block bootstrap.

### Look-ahead bias

I reran the same backtests on data nobody had at the time (`results/look_ahead.csv`):

| Data used | Macro net Sharpe | Gain (95% interval) | Composite net Sharpe | Gain (95% interval) |
|---|---:|---:|---:|---:|
| As published | -0.07 | | 0.22 | |
| Revised values, real release dates | -0.15 | -0.08 (-0.39 to 0.24) | 0.19 | -0.03 (-0.15 to 0.10) |
| Revised values, available at month end | -0.11 | -0.04 (-0.38 to 0.32) | 0.25 | 0.03 (-0.11 to 0.18) |

Revised data changes the macro signal a lot: its z-scores correlate only 0.77 with the real-time ones, and 0.56 if the
data also arrives early. But it doesn't measurably improve performance here. A signal with no edge has little for
look-ahead to inflate, so this doesn't show that look-ahead bias is harmless.

How much the data was revised after its first print (`results/revisions.csv`):

| Series | Vintages | Average revision | Largest |
|---|---:|---:|---:|
| US nonfarm payrolls, monthly change | 236 | 76 thousand jobs | 726 thousand |
| US industrial production, 12-month change | 252 | 1.14 points | 3.76 |
| Japan industrial production, 12-month change | 125 | 0.80 points | 5.49 |
| US CPI, 12-month change | 252 | 0.04 points | 0.16 |
| Euro area HICP, 12-month change | 97 | 0.03 points | 0.31 |

### The data gate

Six checks run before any signal is published: missing, stale, gappy, constant, outlying and future-dated series. On
real data the gate stopped a run that ended in December 2023, because FRED's Japan series hadn't been updated since
April. The sample therefore ends in June 2023. The COVID-19 and 2022 inflation outliers are listed as reviewed in
`config/params.yml` and logged as warnings.

## Data

- **Macro:** full ALFRED vintages of US CPI, payrolls and industrial production, euro area HICP and Japanese industrial
  production. Industrial production stands in for a PMI, because FRED no longer carries the ISM index.
- **Markets:** eight dollar FX pairs, 2, 5 and 10-year Treasuries, the Nasdaq Composite and the Nikkei 225.
- **Carry:** differences between 3-month interbank rates for FX, and yield minus the 3-month bill for Treasuries.

The downloads need no API key. They are cached in `data/fred/` and not committed, because some series belong to third
parties. `inst/fixtures/` holds synthetic data for the tests only: its momentum effect was planted, and its results mean
nothing about markets.

## How it works

```
ALFRED vintages, FRED prices
  -> SQLite: one row per observation and publication date
  -> as_of(date): the latest value published by that date
  -> data gate
  -> month-end signals: carry, momentum, macro surprise, composite
  -> dollar-neutral, rank-weighted portfolio, traded from the next day, with costs
  -> results/, HTML report, Excel workbook
```

The point-in-time query is in `R/pit.R`, the download in `R/fetch_fred.R`, the signals in `R/signals.R`, the backtest in
`R/backtest.R`, and the revised-data versions in `R/look_ahead.R`.

## How to run

```sh
make all                    # real data; the first download takes about five minutes
make test lint
make SOURCE=fixture ingest validate research look-ahead report excel   # synthetic data, written to build/
```

You need R 4.x, pandoc and curl. `make deps` installs the R packages. To use the Excel macros, import the `.bas` files
as described in [excel/README.md](excel/README.md).

## Validated and not validated

Validated: 34 test blocks, including that a revision is invisible before its publication date and that corrupting later
vintages leaves a signal unchanged. The payroll history matches the known first prints for December 2019 (145 thousand)
and April 2020 (-20.5 million). CI runs the tests and the pipeline on the fixtures.

Not validated: the VBA macros, which need desktop Excel. Only their ranking logic is tested, through an R copy.

## Limitations

- The universe is small: 13 instruments, mostly dollar FX, and only US bonds.
- Treasury returns are approximated from par yields. Equity returns leave out dividends and financing, and equities have
  no carry signal, because FRED has no dividend yields.
- The euro area signal starts in 2015 and the Japanese one in 2011, when ALFRED's vintages begin.
- Costs are a flat charge per trade, with no market impact or borrowing costs.
- Signal parameters were kept as they were set for the synthetic data. Nothing was tuned on the real data.

This is research code, not investment advice.

## What I learned

- **A Sharpe ratio needs an interval.** My composite signal has a net Sharpe of 0.22, but the 95% interval runs from -0.19 to
  0.64. I can't claim an edge.
- **Costs were not the excuse.** Even with no trading costs the composite only reaches 0.29.
- **Revisions are large.** US payrolls were revised by 76 thousand jobs on average and by 726 thousand at most, so a backtest has
  to know what was published at the time.
- **A signal with no edge can't show look-ahead bias.** Using revised data gave no measurable gain here. That doesn't make
  look-ahead harmless, because there was little for it to inflate.
- **Data checks earn their place on real data.** My gate stopped a run because the Japan series hadn't been updated for months. I
  ended the sample earlier instead of ignoring it.
