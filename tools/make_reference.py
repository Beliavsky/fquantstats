"""Generate the reference results of quantstats for the tests of fquantstats.

Usage:  python tools/make_reference.py PATH_TO_quantstats

Writes, from data/test_data.csv (daily prices of AAPL, MSFT and C, 2004-2014, from
ffn's tests):

* test/reference.txt: "name n v1 ... vn" lines of metrics of the returns of each
  stock (and of AAPL against MSFT as a benchmark);
* test/expected/: the metrics table (labels and values, as in quantstats'
  tearsheet) with and without a benchmark, and the HTML tables of the tearsheet
  (metrics, end-of-year returns, worst drawdowns), which fquantstats must reproduce.
"""
import os
import sys
import warnings

import numpy as np
import pandas as pd

src = sys.argv[1] if len(sys.argv) > 1 else "../quantstats"
sys.path.insert(0, os.path.abspath(src))
warnings.filterwarnings("ignore")
import quantstats as qs  # noqa: E402
from quantstats import reports, stats  # noqa: E402

here = os.path.dirname(os.path.abspath(__file__))
root = os.path.join(here, "..")
expected = os.path.join(root, "test", "expected")
os.makedirs(expected, exist_ok=True)
lines = []


def put(name, x):
    a = np.atleast_1d(np.asarray(x, dtype=float)).ravel()
    lines.append(f"{name} {a.size} " + " ".join(repr(float(v)) for v in a))


def write(name, text):
    with open(os.path.join(expected, name), "w", newline="\n", encoding="utf-8") as f:
        f.write(text if text.endswith("\n") else text + "\n")


prices = pd.read_csv(os.path.join(root, "data", "test_data.csv"), index_col=0, parse_dates=True)
prices.columns = ["AAPL", "MSFT", "C"]
rets = prices.pct_change().dropna()
rf = 0.02

for name in prices.columns:
    r = rets[name]
    t = f"{name}."
    put(t + "comp", stats.comp(r))
    put(t + "exposure", stats.exposure(r))
    put(t + "win_rate", stats.win_rate(r))
    put(t + "win_rate_m", stats.win_rate(r, aggregate="ME"))
    put(t + "avg_return", stats.avg_return(r))
    put(t + "avg_win", stats.avg_win(r))
    put(t + "avg_loss", stats.avg_loss(r))
    put(t + "volatility", stats.volatility(r))
    put(t + "sharpe", stats.sharpe(r))
    put(t + "sharpe_rf", stats.sharpe(r, rf=rf))
    put(t + "smart_sharpe", stats.smart_sharpe(r))
    put(t + "sortino", stats.sortino(r, rf=rf))
    put(t + "smart_sortino", stats.smart_sortino(r))
    put(t + "adjusted_sortino", stats.adjusted_sortino(r))
    put(t + "psr", stats.probabilistic_sharpe_ratio(r))
    put(t + "psor", stats.probabilistic_sortino_ratio(r))
    put(t + "omega", stats.omega(r, rf=rf))
    put(t + "gain_to_pain", stats.gain_to_pain_ratio(r))
    put(t + "gain_to_pain_m", stats.gain_to_pain_ratio(r, 0, "ME"))
    put(t + "cagr", stats.cagr(r))
    put(t + "cagr_sum", stats.cagr(r, compounded=False, periods=365))
    put(t + "rar", stats.rar(r, rf=rf))
    put(t + "skew", stats.skew(r))
    put(t + "kurtosis", stats.kurtosis(r))
    put(t + "calmar", stats.calmar(r))
    put(t + "ulcer_index", stats.ulcer_index(r))
    put(t + "upi", stats.ulcer_performance_index(r))
    put(t + "serenity", stats.serenity_index(r))
    put(t + "risk_of_ruin", stats.risk_of_ruin(r))
    put(t + "var", stats.value_at_risk(r))
    put(t + "cvar", stats.conditional_value_at_risk(r))
    put(t + "cvar_hist", stats.conditional_value_at_risk(r, method="historical"))
    put(t + "tail_ratio", stats.tail_ratio(r))
    put(t + "payoff_ratio", stats.payoff_ratio(r))
    put(t + "profit_ratio", stats.profit_ratio(r))
    put(t + "profit_factor", stats.profit_factor(r))
    put(t + "cpc_index", stats.cpc_index(r))
    put(t + "common_sense_ratio", stats.common_sense_ratio(r))
    put(t + "outlier_win_ratio", stats.outlier_win_ratio(r))
    put(t + "outlier_loss_ratio", stats.outlier_loss_ratio(r))
    put(t + "recovery_factor", stats.recovery_factor(r))
    put(t + "risk_return_ratio", stats.risk_return_ratio(r))
    put(t + "max_drawdown", stats.max_drawdown(r))
    put(t + "max_drawdown_prices", stats.max_drawdown(prices[name]))
    put(t + "kelly", stats.kelly_criterion(r))
    put(t + "expected_return", stats.expected_return(r))
    put(t + "expected_return_m", stats.expected_return(r, aggregate="ME"))
    put(t + "expected_return_y", stats.expected_return(r, aggregate="YE"))
    put(t + "best_m", stats.best(r, aggregate="ME"))
    put(t + "worst_y", stats.worst(r, aggregate="YE"))
    put(t + "consecutive_wins", stats.consecutive_wins(r))
    put(t + "consecutive_losses", stats.consecutive_losses(r))
    put(t + "autocorr_penalty", stats.autocorr_penalty(r))
    put(t + "drawdown", stats.to_drawdown_series(r).values)
    put(t + "rolling_volatility", stats.rolling_volatility(r).values)
    put(t + "rolling_sharpe", stats.rolling_sharpe(r).values)
    put(t + "rolling_sortino", stats.rolling_sortino(r).values)
    mr = stats.monthly_returns(r)
    put(t + "monthly_returns", mr.values)
    dd = stats.drawdown_details(stats.to_drawdown_series(r))
    put(t + "dd.days", dd["days"].values)
    put(t + "dd.max", dd["max drawdown"].values)
    put(t + "dd.max99", dd["99% max drawdown"].values)

a, b = rets["AAPL"], rets["MSFT"]
g = stats.greeks(a, b)
put("AAPL.MSFT.greeks", [g["beta"], g["alpha"]])
put("AAPL.MSFT.r_squared", stats.r_squared(a, b))
put("AAPL.MSFT.information_ratio", stats.information_ratio(a, b))
put("AAPL.MSFT.treynor", stats.treynor_ratio(a, b, rf=rf))
rg = stats.rolling_greeks(a, b)
put("AAPL.MSFT.rolling_beta", rg["beta"].values)
put("AAPL.MSFT.rolling_alpha", rg["alpha"].values)
# a benchmark with other dates: every other day of MSFT
put("AAPL.MSFT2.r_squared", stats.r_squared(a, b.iloc[::2]))

# Monte Carlo: terminal returns do not depend on the order of the returns; the
# maximum drawdowns of reordered paths are compared statistically
mc = stats.montecarlo(rets["AAPL"], sims=500, seed=0)
term = mc.data.iloc[-1]
put("mc.terminal", [term.min(), term.max(), term.mean()])
dd = mc._maxdd_cache if mc._maxdd_cache is not None else None
_ = mc.maxdd
dd = mc._maxdd_cache
put("mc.maxdd_original", [dd.iloc[0]])
put("mc.maxdd_stats", [dd.mean(), dd.median(), dd.std()])

# the metrics table of the tearsheet, as quantstats' html builds it
for tag, bench in (("solo", None), ("bench", b)):
    returns = a.copy()
    returns.name = "Strategy"
    bench_ = None
    if bench is not None:
        bench_ = qs.utils._prepare_benchmark(bench, returns.index, rf)
        returns, bench_ = reports._match_dates(returns, bench_)
        bench_.name = "Benchmark"
    m = reports.metrics(returns=returns, benchmark=bench_, rf=rf, display=False, mode="full", sep=True,
                        internal="True", compounded=True, periods_per_year=252, prepare_returns=False,
                        benchmark_title="Benchmark" if bench is not None else None,
                        strategy_title="Strategy", match_dates=True)
    rows = ["|".join([str(i)] + [str(v) for v in m.loc[i].values]) if i in m.index and not isinstance(m.loc[i], pd.DataFrame)
            else "" for i in m.index]
    text = "\n".join("|".join([str(idx)] + [str(v) for v in row]) for idx, row in zip(m.index, m.values))
    write(f"metrics_{tag}.txt", text)
    mtrx = m[2:]
    mtrx.index.name = "Metric"
    html = reports._html_table(mtrx)
    html = html.replace("<tr><td></td><td></td><td></td></tr>", '<tr><td colspan="3"><hr></td></tr>')
    html = html.replace("<tr><td></td><td></td></tr>", '<tr><td colspan="2"><hr></td></tr>')
    write(f"metrics_{tag}.html", html)
    if bench is not None:
        yoy = stats.compare(returns, bench, "YE", compounded=True, prepare_returns=False)
        yoy.columns = ["Benchmark", "Strategy", "Multiplier", "Won"]
    else:
        yoy = pd.DataFrame(qs.utils.group_returns(returns, returns.index.year) * 100)
        yoy.columns = ["Return"]
        yoy["Cumulative"] = qs.utils.group_returns(returns, returns.index.year, True) * 100
    yoy.index.name = "Year"
    write(f"eoy_{tag}.html", reports._html_table(yoy))
    dd = stats.to_drawdown_series(returns)
    dd_info = stats.drawdown_details(dd).sort_values(by="max drawdown", ascending=True)[:10]
    dd_info = dd_info[["start", "end", "max drawdown", "days"]]
    dd_info.columns = ["Started", "Recovered", "Drawdown", "Days"]
    write(f"dd_{tag}.html", reports._html_table(dd_info, False))
    print(tag, len(m), "metrics")

with open(os.path.join(root, "test", "reference.txt"), "w", newline="\n") as f:
    f.write("\n".join(lines) + "\n")
print(len(lines), "reference lines")
