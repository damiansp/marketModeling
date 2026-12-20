import numpy as np
import pandas as pd


def red(txt):
    return f'\033[91m{txt}\033[0m'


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
