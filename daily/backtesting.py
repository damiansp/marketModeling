"""Replay the daily trading logic over past prices to score a PARAMS set.

For each trading day t in the test window the backtest rebuilds what the
live pipeline would have seen at t's close, using only data up to t:

- universe: top ``KEEP_N`` stocks by long-run Sortino (as in
  ``best_stocks_by_sortino``), plus the ``stock_watcher`` list, plus anything
  held
- stock metrics: RSI, fair value and high/low geomean percentiles over the
  last ``METRICS_YEARS``, and Sortino (as in ``stock_metrics_calculating``)
- next-day high/low distributions (as in ``ask_bid_determination``)

It then runs the unchanged ``TransactionDeterminer`` for one account and
places each printed order's ``q`` shares as a day limit order on t+1: a buy
fills if that day's low reaches the bid, a sell if the high reaches the ask,
at the open when the open is already past the limit. Sells settle before
buys, buys are capped by cash, and there are no commissions.

The candidate's own ``macd`` drives ``sim1_direction``, so each candidate is
scored as if it were sim1 (in live trading only sim1's ``macd`` is used).

Known limits: the symbol list is today's, so stocks delisted in the past
are missing (survivorship bias), and ``stock_watcher`` is today's list.
"""
import contextlib
from dataclasses import dataclass
import io
import json
import pickle
from time import sleep
import warnings

import numpy as np
import pandas as pd

from best_stocks_by_sortino import (
    KEEP_N, MIN_PRICE, MIN_YEARS, THROTTLE_S, YEARS_OF_DATA, prepare_batches)
from entrypoint import (
    CURRENT_STOCKS, DATA, NEXT_DAY_DISTRIB_WINDOW, P_STATS0_BUY,
    PCT_TO_TRADE_DAILY)
from mod_utils import sortino_ratio
from transacting import TransactionDeterminer
from utils import price_cache

DAYS_PER_YEAR = 252
METRICS_YEARS = 10  # as passed in entrypoint.get_stock_metrics
RSI_WINDOW = 14
FAIR_VALUE_DECAY = 0.9  # StockMetricsCalculator's lmb
GEOMEAN_WINDOW = 125
NEXT_DAY_MACD = (60, 90, 80)  # utils.get_macd defaults
MACD_WARMUP_YEARS = 4  # history kept before the window for EMA warm-up
FRAC_IN = 1.0  # fully invested; the live FRAC_IN is a hand-set signal
ACCOUNT = 'sim1'
# compile_data() needs params for these fixed accounts as well as the sims
ALL_ACCOUNTS = ('et', 'fid', 'schwab', 'dm', ACCOUNT)
FIELDS = ('Open', 'High', 'Low', 'Close', 'Volume')


@dataclass
class MarketData:
    """Inputs shared by every candidate (dates x symbols frames)."""
    test_dates: pd.DatetimeIndex
    close_history: pd.DataFrame  # includes MACD warm-up before test_dates
    open: pd.DataFrame
    high: pd.DataFrame
    low: pd.DataFrame
    rsi: pd.DataFrame
    fair_value: pd.DataFrame
    geomean: pd.DataFrame
    sortino: pd.DataFrame
    in_top: pd.DataFrame  # True where the stock is in that day's top KEEP_N
    next_day: pd.DataFrame  # '<sym>_trend', '<sym>_high_mult', ...
    watch: frozenset[str]

    def next_day_window(self, day: pd.Timestamp) -> pd.DataFrame:
        """Next-day rows the live pipeline would have on ``day``.

        Live uses rows from (day + 1) - NEXT_DAY_DISTRIB_WINDOW calendar
        days; the row for ``day`` itself has no next day yet.
        """
        dates = self.next_day.index
        first = day + pd.Timedelta(days=1 - NEXT_DAY_DISTRIB_WINDOW)
        lo = dates.searchsorted(first, side='left')
        hi = dates.searchsorted(day, side='left')
        return self.next_day.iloc[lo:hi]


def build_market_data(
        test_years: float, start: pd.Timestamp | None = None) -> MarketData:
    """Download (or read cached) prices and precompute all features.

    The test window is ``test_years`` of trading days from the first trading
    day on or after ``start`` (shifted earlier if it would run past the
    data), or the most recent ``test_years`` if ``start`` is None.
    """
    with open(CURRENT_STOCKS) as f:
        watch = frozenset(json.load(f)['stock_watcher'] or [])
    with open(f'{DATA}/all_symbols.pkl', 'rb') as f:
        symbols = sorted(set(pickle.load(f)) | watch)
    prices = _load_prices(symbols)
    close = prices['Close']
    n_days = int(round(test_years * DAYS_PER_YEAR))
    latest_first = len(close.index) - n_days
    first = (latest_first if start is None
             else min(close.index.searchsorted(start), latest_first))
    test_dates = close.index[first:first + n_days]
    start, end = test_dates[0], test_dates[-1]

    def in_window(frame: pd.DataFrame) -> pd.DataFrame:
        return frame.loc[start:end]

    macd_start = start - pd.DateOffset(years=MACD_WARMUP_YEARS)
    next_day_start = start - pd.Timedelta(days=NEXT_DAY_DISTRIB_WINDOW)
    return MarketData(
        test_dates=test_dates,
        close_history=close.loc[macd_start:end],
        open=in_window(prices['Open']),
        high=in_window(prices['High']),
        low=in_window(prices['Low']),
        rsi=in_window(_rolling_pct_rank(_wilder_rsi(close))),
        fair_value=in_window(_rolling_pct_rank(_fair_value_ratio(prices))),
        geomean=in_window(_rolling_pct_rank(_high_low_geomean(close))),
        sortino=in_window(_rolling_sortino(close, METRICS_YEARS)),
        in_top=in_window(_top_by_sortino(close)),
        next_day=_next_day_frame(prices).loc[next_day_start:end],
        watch=watch)


class Backtest:
    """Simulate one PARAMS set trading daily over ``market.test_dates``."""

    def __init__(
            self, market: MarketData, params: dict,
            initial_cash: float = 200_000.) -> None:
        self.market = market
        self.params = params
        self.initial_cash = initial_cash
        self.direction = macd_rising(
            market.close_history, *params['macd']).loc[market.test_dates[0]:]

    def run(self) -> pd.Series:
        """Return the account's value at each close of the test window."""
        cash = self.initial_cash
        shares: dict[str, int] = {}
        dates = self.market.test_dates
        values = [cash]
        for today, tomorrow in zip(dates[:-1], dates[1:]):
            orders = self._orders(today, cash, shares)
            cash = self._fill(orders, tomorrow, cash, shares)
            values.append(cash + self._holdings(tomorrow, shares).sum())
        return pd.Series(values, index=dates)

    def _orders(
            self, day: pd.Timestamp, cash: float,
            shares: dict[str, int]) -> list[tuple[str, int, float]]:
        metrics = self._metrics(day, shares)
        amount = cash + metrics[ACCOUNT].sum()
        determiner = TransactionDeterminer(
            metrics,
            self.market.next_day_window(day),
            FRAC_IN,
            {ACCOUNT: P_STATS0_BUY[ACCOUNT]},
            {account: self.params for account in ALL_ACCOUNTS})
        with _quiet():
            determiner.compile_data()
            determiner.get_target_amounts(ACCOUNT, amount)
            determiner.get_bid_ask_prices(ACCOUNT)
            determiner.get_n_shares_to_buy_or_sell(ACCOUNT)
            determiner.list_transactions(
                ACCOUNT, amount * FRAC_IN, PCT_TO_TRADE_DAILY * amount,
                amount)
        return determiner.orders

    def _metrics(
            self, day: pd.Timestamp, shares: dict[str, int]) -> pd.DataFrame:
        """The stock_metrics frame the live pipeline would build on day."""
        m = self.market
        top = m.in_top.columns[m.in_top.loc[day].to_numpy()]
        held = [s for s, n in shares.items() if n]
        universe = sorted(set(top) | m.watch | set(held))
        price = m.close_history.loc[day, universe]
        universe = price.index[price.notna()]
        return pd.DataFrame({
            'price': price[universe],
            f'{ACCOUNT}_direction': self.direction.loc[day, universe],
            'RSI': m.rsi.loc[day, universe],
            'fair_value_mult': m.fair_value.loc[day, universe],
            'geomean': m.geomean.loc[day, universe],
            'sortino': m.sortino.loc[day, universe],
            ACCOUNT: self._holdings(day, shares).reindex(universe).fillna(0),
        }, index=universe)

    def _fill(
            self, orders: list[tuple[str, int, float]], day: pd.Timestamp,
            cash: float, shares: dict[str, int]) -> float:
        """Fill day-limit orders on ``day``; update shares, return cash."""
        m = self.market
        sells = [o for o in orders if o[1] < 0]
        buys = [o for o in orders if o[1] > 0]
        for symbol, q, limit in sells:
            n = min(-q, shares.get(symbol, 0))
            if n > 0 and m.high.at[day, symbol] >= limit:
                cash += n * max(limit, m.open.at[day, symbol])
                shares[symbol] -= n
        for symbol, q, limit in buys:
            if not m.low.at[day, symbol] <= limit:
                continue
            price = min(limit, m.open.at[day, symbol])
            n = min(q, int(cash // price))
            if n > 0:
                cash -= n * price
                shares[symbol] = shares.get(symbol, 0) + n
        return cash

    def _holdings(
            self, day: pd.Timestamp, shares: dict[str, int]) -> pd.Series:
        """Dollar value of each position at ``day``'s close."""
        held = {s: n for s, n in shares.items() if n}
        if not held:
            return pd.Series(dtype=float)
        n = pd.Series(held, dtype=float)
        return n * self.market.close_history.loc[day, n.index]


def summarize(values: pd.Series) -> dict[str, float]:
    """Sortino ratio (the fitness), total return and max drawdown."""
    return {
        'sortino': sortino_ratio(values.pct_change()),
        'total_return': values.iloc[-1] / values.iloc[0] - 1,
        'max_drawdown': (values / values.cummax() - 1).min()}


def macd_rising(
        close: pd.DataFrame, fast: int, slow: int, signal: int
        ) -> pd.DataFrame:
    """1 where the MACD histogram rose that day, else 0.

    Same formula as ``StockMetricsCalculator._get_macd``, for a whole frame.
    """
    macd = (close.ewm(span=fast, adjust=False).mean()
            - close.ewm(span=slow, adjust=False).mean())
    histogram = macd - macd.ewm(span=signal, adjust=False).mean()
    return 1 * (histogram.diff(1) > 0)


def _load_prices(symbols: list[str]) -> dict[str, pd.DataFrame]:
    """Full daily histories, fetching uncached symbols in throttled batches."""
    for batch in prepare_batches(symbols, batch_size=200):
        if price_cache.missing(batch):
            price_cache.download(batch)
            sleep(THROTTLE_S)
    data = price_cache.download(symbols)
    return {field: data[field].ffill() for field in FIELDS}


def _wilder_rsi(close: pd.DataFrame) -> pd.DataFrame:
    """RSI with Wilder smoothing.

    Seeded from the first value rather than a 14-day mean, which only
    changes the first few weeks of each stock's history.
    """
    delta = close.diff()
    smooth = dict(alpha=1 / RSI_WINDOW, adjust=False, min_periods=RSI_WINDOW)
    gain = delta.clip(lower=0).ewm(**smooth).mean()
    loss = (-delta).clip(lower=0).ewm(**smooth).mean()
    return 100 - 100 / (1 + gain / loss)


def _fair_value_ratio(prices: dict[str, pd.DataFrame]) -> pd.DataFrame:
    """Close over the volume-weighted, exponentially decayed mean price."""
    value = sum(prices[f] for f in ('Close', 'High', 'Low', 'Open')) / 4
    volume = prices['Volume']
    decay = dict(alpha=1 - FAIR_VALUE_DECAY, adjust=True)
    estimate = (
        (volume * value).ewm(**decay).mean() / volume.ewm(**decay).mean())
    return prices['Close'] / estimate


def _high_low_geomean(close: pd.DataFrame) -> pd.DataFrame:
    drop = close / close.rolling(GEOMEAN_WINDOW).max()
    climb = close / close.rolling(GEOMEAN_WINDOW).min()
    return np.sqrt(drop * climb)


def _rolling_pct_rank(frame: pd.DataFrame) -> pd.DataFrame:
    """Each day's percentile within the last METRICS_YEARS of that stock."""
    window = METRICS_YEARS * DAYS_PER_YEAR
    return frame.rolling(window, min_periods=1).rank(pct=True)


def _rolling_sortino(close: pd.DataFrame, years: int) -> pd.DataFrame:
    """Rolling ``mod_utils.sortino_ratio``, NaN where there's no downside."""
    returns = close.pct_change()
    window = years * DAYS_PER_YEAR
    mean = returns.rolling(window, min_periods=2).mean()
    downside = np.sqrt(
        (returns.clip(upper=0) ** 2).rolling(window, min_periods=2).mean())
    return np.sqrt(DAYS_PER_YEAR) * mean / downside.where(downside > 0)


def _top_by_sortino(close: pd.DataFrame) -> pd.DataFrame:
    """Daily top-KEEP_N membership, with best_stocks_by_sortino's filters."""
    sortino = _rolling_sortino(close, YEARS_OF_DATA)
    old_enough = close.notna().cumsum() >= MIN_YEARS * DAYS_PER_YEAR
    eligible = old_enough & (close >= MIN_PRICE)
    rank = sortino.where(eligible).rank(axis=1, ascending=False)
    return rank <= KEEP_N


def _next_day_frame(prices: dict[str, pd.DataFrame]) -> pd.DataFrame:
    """Wide frame in NextDayMultiplier's layout, one row per day."""
    close = prices['Close']
    parts = {
        'trend': macd_rising(close, *NEXT_DAY_MACD),
        'high_mult': prices['High'].shift(-1) / close,
        'low_mult': prices['Low'].shift(-1) / close}
    frames = [
        frame.add_suffix(f'_{name}') for name, frame in parts.items()]
    return pd.concat(frames, axis=1)


@contextlib.contextmanager
def _quiet():
    """Silence TransactionDeterminer's printing and pandas warnings."""
    with contextlib.redirect_stdout(io.StringIO()), \
            warnings.catch_warnings():
        warnings.simplefilter('ignore')
        yield
