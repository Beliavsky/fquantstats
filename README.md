# fquantstats

**Portfolio analytics in modern Fortran.** This is a translation of
[QuantStats](https://github.com/ranaroussi/quantstats) by Ran Aroussi (Apache License 2.0),
packaged for the [Fortran Package Manager](https://fpm.fortran-lang.org). It covers:

- **Metrics.** About 70 of QuantStats' statistics: Sharpe, Sortino and their smart,
  probabilistic and rolling versions, omega, CAGR, Calmar, drawdowns and their details, ulcer
  and serenity indexes, value at risk and expected shortfall, Kelly criterion, risk of ruin,
  tail, payoff, profit and outlier ratios, win rates, alpha, beta, R² and the information ratio.
- **The metrics table.** QuantStats' `reports.metrics` table (basic or full, with or without a
  benchmark), with the same rows and the same text in every cell.
- **Tearsheet.** An HTML tearsheet in QuantStats' layout and style: the metrics, end-of-year
  returns and worst-10-drawdowns tables, the same as QuantStats', plus a table of monthly returns
  shaded like a heatmap in place of the charts. The metrics, monthly returns and drawdowns can also
  be written as CSV files.
- **Monte Carlo.** Paths of reshuffled returns, with statistics of terminal returns and maximum
  drawdowns and the probabilities of a bust or a goal.

It needs no Python. On 10 years of daily returns it computes the full metrics table with a
benchmark in 0.05 s, about 15 times faster than QuantStats' 0.72 s
(`fpm run --example xbench --profile release`).

```
fpm build
fpm test
fpm run --example xqs
```

The only dependency is [fffn](../fffn), a Fortran translation of ffn, used for its time series,
dates, CSV reading, skew and kurtosis. To use fquantstats from another fpm project:

```toml
[dependencies]
fquantstats = { git = "https://github.com/<owner>/fquantstats" }   # or a path
```

## Example

```fortran
use quantstats
use ffn, only: read_series_table, label_len
character(len=label_len), allocatable :: names(:)
type(tseries), allocatable :: px(:)
type(metrics_table) :: t
type(montecarlo_result) :: mc

call read_series_table('data/test_data.csv', names, px)   ! dates in the first column
! prices are converted to returns, as QuantStats does
t = metrics(prepare_returns(px(1)), prepare_returns(px(2)), rf=0.02_dp, mode='full', &
   strategy_title='AAPL', benchmark_title='MSFT')
call write_tearsheet('tearsheet.html', px(1), px(2), rf=0.02_dp, title='AAPL vs MSFT', &
   strategy_title='AAPL', benchmark_title='MSFT')
call write_metrics_csv('metrics.csv', t)
print *, sharpe(prepare_returns(px(1))), max_drawdown(px(1)), cagr(prepare_returns(px(1)))
mc = montecarlo(prepare_returns(px(1)), sims=1000, bust=-0.5_dp, seed=1)
print *, mc%terminal_stats(), mc%bust_probability()
```

`example/xqs.f90` prints the 93-row table and writes the tearsheet and CSV files.

## Modules

| Module | QuantStats | Contents |
| --- | --- | --- |
| `qs_utils` | `utils` | preparing returns, excess returns, prices, aggregation by period, benchmarks, quantiles, the normal distribution |
| `qs_stats` | `stats` | the metrics, rolling metrics, monthly returns, end-of-year comparison, drawdown details |
| `qs_reports` | `reports` | the metrics table, the HTML tables and tearsheet, CSV files |
| `qs_montecarlo` | `_montecarlo` | Monte Carlo of reshuffled returns |
| `quantstats` | | all of the above |

Functions take `tseries` values (dates and values) from fffn. As in QuantStats, the metrics prepare
their input: prices (nonnegative with a maximum above 1) are turned into returns, and a risk-free
rate is turned into excess returns where QuantStats does so.

## Tests

`fpm test` runs 202 checks against QuantStats' own results, written by `tools/make_reference.py`
into `test/reference.txt` and `test/expected/`. All of them pass:

- the metrics of three stocks and the benchmark metrics of one against another, to rounding
  error;
- the full metrics table, with and without a benchmark, cell for cell;
- the HTML of the metrics, end-of-year and drawdowns tables, byte for byte;
- the Monte Carlo terminal statistics, and the maximum-drawdown statistics within 5% (the
  reshuffles use Fortran's random numbers, not numpy's).

To regenerate the reference data: `python tools/make_reference.py <path to quantstats>`.

## Differences from QuantStats

- There are no charts and no downloads (yfinance). Data are read from CSV files.
- In the tearsheet a monthly returns table, shaded from red to green, replaces the charts.
- The benchmark is converted to returns, with NaN values dropped, before its dates are compared
  with the strategy's. QuantStats compares them first. So in QuantStats a leading NaN (from
  `pct_change`) costs a day of data, and benchmark prices are misread as returns.
- Monte Carlo reshuffles use Fortran's `random_number`, so individual paths differ from numpy's.
- `pct_rank` is approximate.
- Two QuantStats quirks are kept, so that the table matches: `metrics` uses the raw returns, not
  the prepared ones, and its smart ratios divide every column by the strategy's autocorrelation
  penalty.

## License

MIT (see `LICENSE`). QuantStats is under the Apache License 2.0. Its license is in
`LICENSE-quantstats.txt`, and `NOTICE` describes the changes.
