#!/usr/bin/env python3
"""Score the current sims and mutated candidates on past prices.

Candidates are the current sim1..sim5 PARAMS plus ``--n`` mutants: two
thirds mutated from BEST_SIM and one third from SECOND_BEST_SIM, as in
``entrypoint.update_sim_vals``. The last ``LOOKBACK_YEARS`` are cut into
back-to-back, non-overlapping windows of ``--years``; ``--windows`` of them
are drawn at random to rank the candidates and ``--holdout`` others to check
the mutants. ``--seed`` fixes both the mutants and the windows.

Every candidate is backtested (see ``backtesting``) on every window. They
are ranked by their median rank (by Sortino ratio) over the selection
windows, ties broken by mean Sortino. A mutant is promoted only if its
Sortino beats its parent's in a majority of the held-out windows; the
current sims are always eligible. The best ``--top`` eligible candidates
are printed as sim1.. entries to paste into PARAMS. A ``spy`` row scores
buying SPY (S&P 500, dividends reinvested) on each window's first day and
holding it, as a benchmark. An ``ew_survivors`` row scores buying equal
amounts of every stock the backtest could trade on that day (priced, at
least MIN_PRICE) and holding them: those are all stocks that still exist
today, so a candidate must beat it to show an edge beyond survivorship
bias.

Usage (from daily/):
    python3 param_searching.py [--n 20] [--years 2] [--windows 6]
        [--holdout 2]
"""
import argparse
import multiprocessing as mp
from pprint import pprint

import numpy as np
import pandas as pd

from backtesting import (
    DAYS_PER_YEAR, Backtest, MarketData, load_history, summarize)
from best_stocks_by_sortino import MIN_PRICE
from entrypoint import BEST_SIM, PARAMS, SECOND_BEST_SIM, mutate
from utils import price_cache

LOOKBACK_YEARS = 25
BENCHMARK = 'SPY'
SURVIVORS = 'ew_survivors'
SUMMARY_COLS = [
    'median_rank', 'mean_sortino', 'mean_return', 'beats_parent',
    'eligible']

_market: MarketData | None = None  # set in each worker process


def main() -> None:
    args = _parse_args()
    np.random.seed(args.seed)
    candidates = _candidates(args.n)
    print('Preparing market data...')
    history = load_history()
    n_days = int(round(args.years * DAYS_PER_YEAR))
    selection, holdout = _window_starts(
        history.dates, n_days, args.windows, args.holdout)
    windows = {
        _label(prefix, history.dates[first]): history.window(first, n_days)
        for prefix, firsts in (('S', selection), ('H', holdout))
        for first in firsts}
    del history  # the windows hold all the backtests need
    scores = {
        label: _score_window(market, candidates, args.jobs)
        for label, market in windows.items()}
    sortinos = pd.DataFrame(
        {label: score.sortino for label, score in scores.items()})
    returns = pd.DataFrame(
        {label: score.total_return for label, score in scores.items()})
    table = _rank(sortinos, returns, candidates)
    print(table[SUMMARY_COLS].round(3).to_string())
    eligible = table.index[table.eligible.astype(bool)]
    best = eligible.drop(BENCHMARK.lower(), errors='ignore')[:args.top]
    params = dict(candidates)
    print(f'\nTop {args.top} eligible as PARAMS entries:')
    pprint({f'sim{i}': params[label] for i, label in enumerate(best, 1)})


def _parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    parser.add_argument('--n', type=int, default=20, help='mutants to add')
    parser.add_argument(
        '--years', type=float, default=2, help='length of each window')
    parser.add_argument(
        '--windows', type=int, default=6,
        help='windows used to rank the candidates')
    parser.add_argument(
        '--holdout', type=int, default=2,
        help='other windows a mutant must beat its parent on')
    parser.add_argument(
        '--top', type=int, default=5, help='candidates to print as PARAMS')
    parser.add_argument('--jobs', type=int, default=mp.cpu_count())
    parser.add_argument('--seed', type=int, default=None)
    args = parser.parse_args()
    if args.windows < 1 or args.holdout < 0:
        parser.error('need --windows >= 1 and --holdout >= 0')
    if args.n > 0 and args.holdout == 0:
        parser.error('mutants are checked on held-out windows: need '
                     '--holdout >= 1')
    if (args.windows + args.holdout) * args.years > LOOKBACK_YEARS:
        parser.error(
            f'(--windows + --holdout) * --years must be at most '
            f'{LOOKBACK_YEARS}')
    return args


def _window_starts(
        dates: pd.DatetimeIndex, n_days: int, n_selection: int,
        n_holdout: int) -> tuple[list[int], list[int]]:
    """Positions in ``dates`` of the first day of each window.

    The last LOOKBACK_YEARS are cut into back-to-back slots of ``n_days``
    trading days (from a random offset, so the slot edges vary), and
    distinct slots are drawn for the selection and held-out windows.
    """
    earliest = dates.searchsorted(
        dates[-1] - pd.DateOffset(years=LOOKBACK_YEARS))
    span = len(dates) - earliest
    n_slots = span // n_days
    if n_slots < n_selection + n_holdout:
        raise ValueError(
            f'only {n_slots} windows of {n_days} trading days fit in the '
            f'last {LOOKBACK_YEARS} years')
    offset = np.random.randint(span - n_slots * n_days + 1)
    slots = np.random.permutation(n_slots)[:n_selection + n_holdout]
    firsts = [int(earliest + offset + slot * n_days) for slot in slots]
    return sorted(firsts[:n_selection]), sorted(firsts[n_selection:])


def _label(prefix: str, start: pd.Timestamp) -> str:
    """Column name for a window: 'S' (selection) or 'H' (held out) + start."""
    return f'{prefix}{start:%Y-%m-%d}'


def _candidates(n_mutants: int) -> list[tuple[str, dict]]:
    """Current sims, then mutants labelled by their parent."""
    sims = sorted(k for k in PARAMS if k.startswith('sim'))
    out = [(sim, PARAMS[sim]) for sim in sims]
    best, second = f'sim{BEST_SIM}', f'sim{SECOND_BEST_SIM}'
    for i in range(n_mutants):
        parent = second if i % 3 == 2 else best
        out.append((f'{parent}_mut{i + 1}', mutate(PARAMS[parent])))
    return out


def _parent(label: str) -> str | None:
    """The sim a mutant was made from ('sim4_mut3' -> 'sim4')."""
    return label.split('_mut')[0] if '_mut' in label else None


def _score_window(
        market: MarketData, candidates: list[tuple[str, dict]],
        jobs: int) -> pd.DataFrame:
    """Sortino and total return of every candidate and benchmark."""
    print(f'Backtesting {len(candidates)} candidates over '
          f'{market.test_dates[0].date()}..{market.test_dates[-1].date()}')
    with mp.Pool(jobs, initializer=_init_worker,
                 initargs=(market,)) as pool:
        results = pool.map(_score, [params for _, params in candidates])
    results += [
        summarize(_buy_and_hold(BENCHMARK, market.test_dates)),
        summarize(_equal_weight_survivors(market))]
    labels = [label for label, _ in candidates]
    labels += [BENCHMARK.lower(), SURVIVORS]
    return pd.DataFrame(results, index=labels)[['sortino', 'total_return']]


def _rank(
        sortinos: pd.DataFrame, returns: pd.DataFrame,
        candidates: list[tuple[str, dict]]) -> pd.DataFrame:
    """Per-window Sortinos plus the ranking and promotion columns.

    ``mean_return`` is the mean total return over the selection windows
    (each one ``--years`` long); it is shown but does not affect ranking.

    ``beats_parent`` counts the held-out windows where a mutant's Sortino
    beats its parent's; ``eligible`` is True for the current sims and for
    mutants that win a majority of them.
    """
    selection = [c for c in sortinos if c.startswith('S')]
    holdout = [c for c in sortinos if c.startswith('H')]
    table = sortinos.copy()
    table['median_rank'] = (
        sortinos[selection].rank(ascending=False).median(axis=1))
    table['mean_sortino'] = sortinos[selection].mean(axis=1)
    table['mean_return'] = returns[selection].mean(axis=1)
    table['beats_parent'] = np.nan
    table['eligible'] = True
    for label, _ in candidates:
        parent = _parent(label)
        if parent is None:
            continue
        wins = (sortinos.loc[label, holdout]
                > sortinos.loc[parent, holdout]).sum()
        table.loc[label, 'beats_parent'] = wins
        table.loc[label, 'eligible'] = wins > len(holdout) / 2
    table.loc[[BENCHMARK.lower(), SURVIVORS], 'eligible'] = False
    return table.sort_values(
        ['median_rank', 'mean_sortino'], ascending=[True, False])


def _buy_and_hold(symbol: str, dates: pd.DatetimeIndex) -> pd.Series:
    """Value of one share bought at the first close and held.

    Uses the (adjusted) Close, so dividends count only if the symbol pays
    them. All NaN if ``symbol`` has no price on the first day.
    """
    end = dates[-1] + pd.Timedelta(days=1)
    close = price_cache.download([symbol], dates[0], end)['Close'][symbol]
    close = close.reindex(dates).ffill()
    return close if close.notna().all() else close * np.nan


def _equal_weight_survivors(market: MarketData) -> pd.Series:
    """Value of equal amounts of every tradable stock, bought at the first
    close and held (all of them survived to today)."""
    close = market.close_history.loc[market.test_dates]
    first = close.iloc[0]
    held = first.index[first.notna() & (first >= MIN_PRICE)]
    return (close[held] / first[held]).mean(axis=1)


def _init_worker(market: MarketData) -> None:
    global _market
    _market = market


def _score(params: dict) -> dict[str, float]:
    return summarize(Backtest(_market, params).run())


if __name__ == '__main__':
    main()
