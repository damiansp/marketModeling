#!/usr/bin/env python3
"""Check that the backtest sees what the live pipeline sees.

For a few symbols, on the latest trading day, compare the live stock
metrics (``StockMetricsCalculator``) and next-day distributions
(``NextDayMultiplier``) with what ``backtesting.Backtest`` builds for the
same day, for every distinct ``macd`` in PARAMS. Prints the largest
difference per column and exits non-zero if any exceeds its tolerance.

Usage (from daily/): python3 parity_check.py [SYMBOL ...]
"""
import contextlib
import dataclasses
import io
import sys

import pandas as pd

from ask_bid_determination import NextDayMultiplier
from backtesting import Backtest, load_history
from entrypoint import NEXT_DAY_DISTRIB_WINDOW, PARAMS, account_macds
from mod_utils import direction_col, trend_col
from stock_metrics_calculating import StockMetricsCalculator

DEFAULT_SYMBOLS = ['A', 'AAPL', 'GEV', 'KO', 'MSFT', 'NVDA', 'Q', 'SNDK']
METRICS_YEARS = 10  # as in entrypoint.get_stock_metrics
WINDOW_DAYS = 252  # backtest window ending on the latest day
# percentiles differ a little because live ranks over 10 calendar years
# less each feature's warm-up (e.g. geomean's 125-day high/low) and the
# backtest over a full 2520 trading days; RSI also seeds its averages
# differently (14-day mean vs first value)
TOLERANCES = {
    'RSI': 0.02, 'fair_value_mult': 0.02, 'geomean': 0.03,
    'sortino': 0.05, 'sortino_years': 0.05, 'volatility': 1e-6,
    'direction': 0, 'high_mult': 1e-9, 'low_mult': 1e-9, 'vol': 1e-6,
    'trend': 0}


def main(symbols: list[str]) -> int:
    macds = account_macds()
    live_metrics, live_next = _live(symbols, macds)
    bt_metrics, bt_next = _backtest(symbols, macds)
    diffs = {}
    for col in ['RSI', 'fair_value_mult', 'geomean', 'sortino',
                'sortino_years', 'volatility']:
        diffs[col] = _max_diff(live_metrics[col], bt_metrics[col])
    diffs['direction'] = max(
        _max_diff(live_metrics[direction_col(m)], bt_metrics[direction_col(m)])
        for m in macds)
    dates = live_next.index.intersection(bt_next.index)
    print(f'next-day rows compared: {len(dates)} '
          f'({dates[0].date()}..{dates[-1].date()})')
    for kind in ('high_mult', 'low_mult', 'vol'):
        cols = [f'{s}_{kind}' for s in symbols]
        diffs[kind] = _max_diff(live_next.loc[dates, cols],
                                bt_next.loc[dates, cols])
    # only rows with prices count: before a listing the live trend is NaN
    # and the backtest's 0, and both have no next-day multiples there
    priced = live_next.loc[dates, [f'{s}_high_mult' for s in symbols]]
    priced.columns = symbols
    diffs['trend'] = max(
        _max_diff(
            live_next.loc[dates, cols].where(priced.notna().to_numpy()),
            bt_next.loc[dates, cols].where(priced.notna().to_numpy()))
        for cols in ([trend_col(s, m) for s in symbols] for m in macds))
    failed = False
    for col, diff in diffs.items():
        ok = diff <= TOLERANCES[col]
        failed |= not ok
        print(f'{col:16s} max |live - backtest| = {diff:.6f}  '
              f'(tolerance {TOLERANCES[col]})  {"ok" if ok else "MISMATCH"}')
    return int(failed)


def _live(
        symbols: list[str], macds: list[tuple[int, int, int]]
        ) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Live metrics (by symbol) and next-day rows (by date)."""
    with contextlib.redirect_stdout(io.StringIO()):
        metrics = StockMetricsCalculator(
            symbols, METRICS_YEARS, macds).get_metrics().set_index('stock')
        nd = NextDayMultiplier(symbols, NEXT_DAY_DISTRIB_WINDOW, macds)
        next_day = nd.get_next_day_distributions()
    next_day.index = pd.DatetimeIndex(
        nd.data[('Date', '')].reindex(next_day.index))
    return metrics, next_day


def _backtest(
        symbols: list[str], macds: list[tuple[int, int, int]]
        ) -> tuple[pd.DataFrame, pd.DataFrame]:
    """What Backtest builds on the latest day, one MACD at a time."""
    history = dataclasses.replace(
        load_history(symbols), watch=frozenset(symbols))
    n = len(history.dates)
    market = history.window(n - WINDOW_DAYS, WINDOW_DAYS)
    day = market.test_dates[-1]
    params = next(iter(PARAMS.values()))
    metrics, next_days = None, []
    for macd in macds:
        backtest = Backtest(market, {**params, 'macd': macd})
        frame = backtest._metrics(day, {})
        metrics = frame if metrics is None else metrics.join(
            frame[[direction_col(macd)]])
        next_days.append(backtest._next_day_window(day))
    next_day = pd.concat(next_days, axis=1)
    return metrics, next_day.loc[:, ~next_day.columns.duplicated()]


def _max_diff(a: pd.DataFrame | pd.Series,
              b: pd.DataFrame | pd.Series) -> float:
    """Largest absolute difference; NaN on one side only counts as inf."""
    a, b = a.align(b, join='inner')
    diff = (a - b).abs()
    one_nan = a.isna() ^ b.isna()
    if one_nan.to_numpy().any():
        return float('inf')
    return float(diff.max().max() if isinstance(diff, pd.DataFrame)
                 else diff.max())


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:] or DEFAULT_SYMBOLS))
