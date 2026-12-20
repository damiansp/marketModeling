#!/usr/bin/env python3
"""Score the current sims and mutated candidates on past prices.

Candidates are the current sim1..sim5 PARAMS plus ``--n`` mutants: two
thirds mutated from BEST_SIM and one third from SECOND_BEST_SIM, as in
``entrypoint.update_sim_vals``. Each is backtested (see ``backtesting``)
in parallel over the same ``--years`` window, which starts on a random date
chosen so the whole window lies within the last ``LOOKBACK_YEARS``, and is
ranked by Sortino ratio. ``--seed`` fixes both the mutants and the window.
The best ``--top`` are printed as sim1.. entries to paste into PARAMS.
A ``spy`` row scores buying SPY (S&P 500, dividends reinvested) on the
first day and holding it to the end, as a benchmark.

Usage (from daily/): python3 param_searching.py [--n 20] [--years 3]
"""
import argparse
import multiprocessing as mp
from pprint import pprint

import numpy as np
import pandas as pd

from backtesting import Backtest, MarketData, build_market_data, summarize
from entrypoint import BEST_SIM, PARAMS, SECOND_BEST_SIM, mutate
from utils import price_cache

LOOKBACK_YEARS = 25
BENCHMARK = 'SPY'

_market: MarketData | None = None  # set in each worker process


def main() -> None:
    args = _parse_args()
    np.random.seed(args.seed)
    candidates = _candidates(args.n)
    start = _random_start(args.years)
    print(f'Preparing {args.years} years of market data from about '
          f'{start.date()}...')
    market = build_market_data(args.years, start)
    print(f'Backtesting {len(candidates)} candidates over '
          f'{market.test_dates[0].date()}..{market.test_dates[-1].date()}')
    with mp.Pool(args.jobs, initializer=_init_worker,
                 initargs=(market,)) as pool:
        results = pool.map(_score, [params for _, params in candidates])
    table = pd.DataFrame(
        results, index=[label for label, _ in candidates])
    table.loc[BENCHMARK.lower()] = summarize(
        _buy_and_hold(BENCHMARK, market.test_dates))
    table = table.sort_values('sortino', ascending=False)
    print(table.round(4).to_string())
    best = table.index.drop(BENCHMARK.lower())[:args.top]
    params = dict(candidates)
    print(f'\nTop {args.top} as PARAMS entries:')
    pprint({f'sim{i}': params[label] for i, label in enumerate(best, 1)})


def _parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    parser.add_argument('--n', type=int, default=20, help='mutants to add')
    parser.add_argument(
        '--years', type=float, default=3,
        help='length of the randomly placed test window')
    parser.add_argument(
        '--top', type=int, default=5, help='candidates to print as PARAMS')
    parser.add_argument('--jobs', type=int, default=mp.cpu_count())
    parser.add_argument('--seed', type=int, default=None)
    args = parser.parse_args()
    if not 0 < args.years < LOOKBACK_YEARS:
        parser.error(f'--years must be between 0 and {LOOKBACK_YEARS}')
    return args


def _random_start(years: float) -> pd.Timestamp:
    """Uniform random start date, so the window ends by today."""
    today = pd.Timestamp.today().normalize()
    earliest = today - pd.DateOffset(years=LOOKBACK_YEARS)
    latest = today - pd.Timedelta(days=years * 365.25)
    return earliest + (latest - earliest) * np.random.uniform()


def _candidates(n_mutants: int) -> list[tuple[str, dict]]:
    """Current sims, then mutants labelled by their parent."""
    sims = sorted(k for k in PARAMS if k.startswith('sim'))
    out = [(sim, PARAMS[sim]) for sim in sims]
    best, second = f'sim{BEST_SIM}', f'sim{SECOND_BEST_SIM}'
    for i in range(n_mutants):
        parent = second if i % 3 == 2 else best
        out.append((f'{parent}_mut{i + 1}', mutate(PARAMS[parent])))
    return out


def _buy_and_hold(symbol: str, dates: pd.DatetimeIndex) -> pd.Series:
    """Value of one share bought at the first close and held.

    Uses the (adjusted) Close, so dividends count only if the symbol pays
    them. All NaN if ``symbol`` has no price on the first day.
    """
    end = dates[-1] + pd.Timedelta(days=1)
    close = price_cache.download([symbol], dates[0], end)['Close'][symbol]
    close = close.reindex(dates).ffill()
    return close if close.notna().all() else close * np.nan


def _init_worker(market: MarketData) -> None:
    global _market
    _market = market


def _score(params: dict) -> dict[str, float]:
    return summarize(Backtest(_market, params).run())


if __name__ == '__main__':
    main()
