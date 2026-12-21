import numpy as np
import pandas as pd


def red(txt):
    return f'\033[91m{txt}\033[0m'


def alert(txt: str) -> str:
    """Bold white on red, for warnings that must not get lost among the
    (plain) red progress messages."""
    return f'\033[1;97;41m{txt}\033[0m'


def trend_col(symbol: str, macd: tuple[int, int, int]) -> str:
    """Next-day-distribution column holding 1 where ``symbol``'s MACD
    histogram, with these (fast, slow, signal) params, rose that day."""
    fast, slow, signal = macd
    return f'{symbol}_trend_{fast}_{slow}_{signal}'


def direction_col(macd: tuple[int, int, int]) -> str:
    """Stock-metrics column holding 1 where the MACD histogram, with these
    (fast, slow, signal) params, rose on the last day. Named by the params so
    a changed 'macd' in PARAMS needs (and gets) a new column."""
    fast, slow, signal = macd
    return f'direction_{fast}_{slow}_{signal}'


VOLATILITY_SPAN = 20


def true_range_volatility(
        high: pd.DataFrame | pd.Series, low: pd.DataFrame | pd.Series,
        close: pd.DataFrame | pd.Series) -> pd.DataFrame | pd.Series:
    """Exponentially weighted (span 20) average true range, as a fraction of
    the prior close: the typical size of a day's move, including gaps.

    Used to express next-day highs and lows in units of the volatility at
    the time, so limit prices adapt to calm and turbulent periods.
    """
    prior = close.shift(1)
    true_range = np.maximum(high, prior) - np.minimum(low, prior)
    return (true_range / prior).ewm(
        span=VOLATILITY_SPAN, adjust=False,
        min_periods=VOLATILITY_SPAN).mean()


def sortino_ratio(returns: pd.Series) -> float:
    """Annualized Sortino ratio of daily returns (target return 0).

    Downside deviation is the root mean square of the negative returns over
    all days. NaN returns are ignored; NaN if there are no down days.
    """
    returns = returns[returns.notnull()]
    downside = np.sqrt((returns.clip(upper=0) ** 2).mean())
    if not downside > 0:
        return np.nan
    return np.sqrt(252) * returns.mean() / downside
