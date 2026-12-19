"""Same-day, per-symbol disk cache in front of ``yf.download``.

Each symbol's full daily price history is downloaded at most once per
calendar day and stored as ``<root>/<YYYY-MM-DD>/<SYMBOL>.pkl``. Folders
from earlier days are deleted, so prices are refreshed on the next day.
"""
from collections.abc import Callable, Iterable
from datetime import date
from pathlib import Path
import shutil
import sys

import numpy as np
import pandas as pd

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.append(str(REPO_ROOT))
import yf_clone.yfinance as yf  # noqa: E402

CACHE_ROOT = REPO_ROOT / 'data' / 'price_cache'
FIELDS = ['Close', 'High', 'Low', 'Open', 'Volume']


class PriceCache:
    """Serve daily OHLCV data from disk, downloading only uncached symbols."""

    def __init__(
            self,
            root: Path = CACHE_ROOT,
            today: date | None = None,
            fetch: Callable[..., pd.DataFrame] = yf.download) -> None:
        """
        Args:
        - root: folder holding one sub-folder of pickles per calendar day
        - today: the date whose cache is used (defaults to today)
        - fetch: the download function, called like ``yf.download``
        """
        self.today = today or date.today()
        self.dir = root / self.today.isoformat()
        self.dir.mkdir(parents=True, exist_ok=True)
        self._fetch = fetch
        self._remove_stale_days(root)

    def missing(self, symbols: Iterable[str]) -> list[str]:
        """Return the symbols that have no cached data for today."""
        return [s for s in symbols if not self._path(s).exists()]

    def download(
            self,
            symbols: str | Iterable[str],
            start: object = None,
            end: object = None,
            session: object = None) -> pd.DataFrame:
        """Drop-in for ``yf.download(symbols, start, end, session=...)``.

        Returns (field, symbol) columns over dates in [start, end). Symbols
        with no data get all-NaN columns, as ``yf.download`` gives them.
        """
        symbols = (
            [symbols] if isinstance(symbols, str) else sorted(set(symbols)))
        self._download_missing(self.missing(symbols), session)
        cached = {
            s: pd.read_pickle(self._path(s))
            for s in symbols if self._path(s).exists()}
        if not cached:  # same empty shape yf.download gives on failure
            return pd.DataFrame(
                index=pd.DatetimeIndex([], name='Date'),
                columns=pd.MultiIndex.from_product([FIELDS, symbols]))
        data = pd.concat(cached, axis=1).swaplevel(axis=1)
        fields = data.columns.get_level_values(0).unique()
        data = data.reindex(
            columns=pd.MultiIndex.from_product([fields, symbols]))
        return data.loc[self._in_range(data.index, start, end)].sort_index()

    def _download_missing(
            self, symbols: list[str], session: object) -> None:
        """Download full histories for symbols and pickle each one."""
        if not symbols:
            return
        raw = self._fetch(symbols, period='max', session=session)
        if raw is None or raw.empty:
            return
        for symbol in symbols:
            if symbol not in raw.columns.get_level_values(1):
                continue
            prices = raw.xs(symbol, axis=1, level=1).dropna(how='all')
            if prices.empty:  # not cached, so retried on the next call
                continue
            tmp = self._path(symbol).with_suffix('.tmp')
            prices.to_pickle(tmp)
            tmp.replace(self._path(symbol))  # never leave a partial pickle

    def _path(self, symbol: str) -> Path:
        return self.dir / f'{symbol}.pkl'

    def _remove_stale_days(self, root: Path) -> None:
        """Delete cache folders for dates other than today."""
        for folder in root.iterdir():
            is_stale = folder.is_dir() and folder != self.dir
            if is_stale and _is_date(folder.name):
                shutil.rmtree(folder)

    @staticmethod
    def _in_range(index: pd.Index, start: object, end: object) -> np.ndarray:
        """Mask for start <= date < end, ignoring the bounds' time zones."""
        mask = np.ones(len(index), dtype=bool)
        if start is not None:
            mask &= index >= _naive(start)
        if end is not None:
            mask &= index < _naive(end)
        return mask


def missing(symbols: Iterable[str]) -> list[str]:
    """Return the symbols not yet cached today."""
    return PriceCache().missing(symbols)


def download(
        symbols: str | Iterable[str],
        start: object = None,
        end: object = None,
        session: object = None) -> pd.DataFrame:
    """Cached ``yf.download``; see ``PriceCache.download``."""
    return PriceCache().download(symbols, start, end, session)


def _naive(timestamp: object) -> pd.Timestamp:
    ts = pd.Timestamp(timestamp)
    return ts.tz_convert(None) if ts.tzinfo is not None else ts


def _is_date(name: str) -> bool:
    try:
        date.fromisoformat(name)
        return True
    except ValueError:
        return False
