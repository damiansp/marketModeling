from datetime import datetime, timedelta
import multiprocessing as mp

from curl_cffi import requests
import numpy as np
import pandas as pd
#import yfinance as yf

from mod_utils import (
    alert, direction_col, sortino_ratio, true_range_volatility)
from utils import price_cache


TOMORROW = (datetime.now() + timedelta(1)).date()
DAYS_PER_YEAR = 252
N_JOBS = 20
session = requests.Session(impersonate='chrome')


class StockMetricsCalculator:
    def __init__(
            self, stocks, years_of_data, macds,
            rsi_window=14, lmb=0.9):
        '''macds: (fast, slow, signal) params, one direction column each'''
        self.stocks = stocks
        self.start = TOMORROW - timedelta(int(round(years_of_data * 365.25)))
        self.data = self._get_data()
        self.macds = macds
        self.rsi_window = rsi_window
        self.lmb = lmb

    def _get_data(self):
        data = (
            price_cache
            .download(
                self.stocks,
                start=str(self.start),
                end=str(TOMORROW),
                session=session)
            .rename(columns={'Close': 'AdjClose'})
            .sort_index())
        for s in self.stocks:
            data[('Close', s)] = data[('AdjClose', s)].copy()
        data.fillna(method='ffill')
        return data

    def get_metrics(self, plot=False):
        print('Getting metrics...')
        manager = mp.Manager()
        out = manager.list()
        pool = mp.Pool(N_JOBS)
        for stock in self.stocks:
            pool.apply_async(self._process_stock, args=(stock, out))
        pool.close()
        pool.join()
        out = out[:]  # convert managed list to regular list
        out_df = self._format_output(out)
        return out_df

    def _process_stock(self, stock, out):
        print('Processing:', stock)
        stock_data = self._get_stock_data(stock)
        n = len(stock_data.AdjClose[stock_data.AdjClose.notnull()])
        direction_cols = [direction_col(macd) for macd in self.macds]
        for dir_col, macd in zip(direction_cols, self.macds):
            stock_data[dir_col] = self._get_macd(stock_data, *macd)
        stock_data['rsi'] = self._get_rsi(stock_data)
        stock_data.rsi = stock_data.rsi.rank(pct=True)
        stock_data.fillna(method='ffill', inplace=True)
        stock_data.fillna(method='bfill', inplace=True)
        daily_returns = self._get_daily_returns(stock_data.AdjClose)
        sortino = self._get_sortino(daily_returns)
        stock_data = self._get_updown_geomean(stock_data, n)
        stock_data = self._get_fair_value(stock_data, n)
        stats = [
            stock_data.AdjClose.tolist()[-1],
            stock_data.rsi.tolist()[-1],
            stock_data.resid.tolist()[-1],  # 'fair value'
            stock_data.geomean.tolist()[-1],
            sortino,
            (n - 1) / DAYS_PER_YEAR,  # years of returns behind the Sortino
            true_range_volatility(
                stock_data.High, stock_data.Low, stock_data.AdjClose
            ).tolist()[-1],
        ] + [stock_data[col].tolist()[-1] for col in direction_cols]
        out.append([stock, *stats])

    def _get_stock_data(self, stock):
        sub = self.data.loc[:, [x for x in list(self.data) if x[1] == stock]]
        first_val = sub.AdjClose[stock][sub.AdjClose[stock].notnull()].index[0]
        sub = sub.loc[first_val:, :]
        sub.columns = sub.columns.to_series().apply(lambda x: x[0])
        sub.fillna(method='ffill', inplace=True)
        return sub

    @staticmethod
    def _get_macd(stock_data, fast=60, slow=90, signal=80):
        df = stock_data.copy()
        exp1 = df.AdjClose.ewm(span=fast, adjust=False).mean()
        exp2 = df.AdjClose.ewm(span=slow, adjust=False).mean()
        macd = exp1 - exp2
        exp3 = macd.ewm(span=signal, adjust=False).mean()
        histo = macd - exp3
        hdiff = histo.diff(1)
        is_rising = 1 * (hdiff > 0)
        return is_rising

    def _get_rsi(self, stock_data):
        window = self.rsi_window
        df = stock_data.copy()
        df['deltas'] = df.AdjClose.diff(1)
        df['gains'] = df.deltas.clip(lower=0)
        df['losses'] = df.deltas.clip(upper=0).abs()
        df['avg_gain'] = (
            df
            .gains
            .rolling(window=window, min_periods=window)
            .mean()[:window + 1])
        df['avg_loss'] = (
            df
            .losses
            .rolling(window=window, min_periods=window)
            .mean()[:window + 1])
        # avg gains
        pd.options.mode.chained_assignment = None
        for i, row in enumerate(df.avg_gain.iloc[window + 1:]):
            df.avg_gain.iloc[i + window + 1] = (
                (df.avg_gain.iloc[i + window] * (window - 1) 
                 + df.gains.iloc[i + window + 1]) 
                / window)
        # avg losses
        for i, row in enumerate(df.avg_loss.iloc[window + 1:]):
            df.avg_loss.iloc[i + window + 1] = (
                (df.avg_loss.iloc[i + window] * (window - 1)
                 + df.losses.iloc[i + window + 1])
                / window)
        df['rs'] = df.avg_gain / df.avg_loss
        df['rsi'] = 100 - (100 / (1. + df.rs))
        return df.rsi

    @staticmethod
    def _get_daily_returns(x):
        idx = x.index
        n = len(x)
        x = np.array(x)
        returns = x[1:n] / x[0:(n-1)] - 1
        returns = pd.Series(returns, index=idx[1:])
        return returns

    @staticmethod
    def _get_sortino(returns, window=None):
        n = len(returns)
        if window is None:
            window = n
        if len(returns) > window:
            returns = returns[(n - window):n]
        return sortino_ratio(returns)

    @staticmethod
    def _get_updown_geomean(stock_data, n):
        WINDOW = min(n // 2, 125)
        stock_data['ann_high'] = (
            stock_data.AdjClose.rolling(window=WINDOW).max())
        stock_data['ann_low'] = (
            stock_data.AdjClose.rolling(window=WINDOW).min())
        stock_data['drop'] = stock_data.AdjClose / stock_data.ann_high
        stock_data['climb'] = stock_data.AdjClose / stock_data.ann_low
        stock_data['geomean'] = np.sqrt(stock_data['drop'] * stock_data.climb)
        stock_data.geomean = stock_data.geomean.rank(pct=True)
        return stock_data

    def _get_fair_value(self, stock_data, n):
        stock_data['W'] = [self.lmb ** t for t in range(n)][::-1]
        stock_data['n_samp'] = (stock_data.Volume / 100)  * stock_data.W
        stock_data['value'] = (
            (stock_data.AdjClose
             + stock_data.High
             + stock_data.Low
             + stock_data.Open) 
            / 4)
        stock_data['est'] = np.nan
        for day in stock_data.index:
            sub = stock_data[stock_data.index <= day]
            weights = sub.n_samp
            weights = weights / weights.sum()
            values = sub.value
            est = np.dot(weights, values)
            stock_data.loc[day, 'est'] = est
        stock_data['resid'] = stock_data.AdjClose / stock_data.est
        stock_data.resid = stock_data.resid.rank(pct=True)
        return stock_data

    def _format_output(self, out):
        direction_cols = [direction_col(macd) for macd in self.macds]
        print('out:', out)
        print('dir cols:', len(direction_cols))
        out_df = pd.DataFrame(
            data=out,
            columns=[
                'stock', 'price', 'RSI', 'fair_value_mult', 'geomean',
                'sortino', 'sortino_years', 'volatility'
            ] + direction_cols)
        self._warn_missing_metrics(out_df)
        out_df['RSIRev'] = 1 - out_df.RSI
        out_df = out_df[[
            'stock', 'price'
            ] + direction_cols + [
                'RSI', 'RSIRev', 'fair_value_mult', 'geomean', 'sortino',
                'sortino_years', 'volatility'
            ]]
        out_df.sort_values('stock', inplace=True)
        return out_df

    @staticmethod
    def _warn_missing_metrics(out_df: pd.DataFrame) -> None:
        """Name stocks whose status will be NaN: they get no target, and if
        held they are never sold. Usually too little price history (e.g. a
        delisted or acquired symbol)."""
        status_cols = ['RSI', 'fair_value_mult', 'geomean']
        missing = out_df.loc[out_df[status_cols].isna().any(axis=1), 'stock']
        if len(missing):
            print(alert(
                f'WARNING: no status for {sorted(missing)}: they will not be '
                f'bought or sold. Check whether they are still listed.'))


    
