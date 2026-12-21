from datetime import datetime, timedelta
import sys

import pandas as pd

sys.path.append('..')
from utils.stock_loader import Loader
from utils.utils import get_macd

from mod_utils import trend_col, true_range_volatility


TOMORROW = (datetime.now() + timedelta(1)).date()
# extra history so the MACD's EMAs have settled by the first kept day (as in
# backtesting.MACD_WARMUP_YEARS)
MACD_WARMUP_DAYS = 4 * 365


class NextDayMultiplier:
    '''For a set of stock symbols, get the distribution of next-day values as a
    multiple of current day closing price
    '''
    def __init__(
            self, stocks: list[str], n_days: int,
            macds: list[tuple[int, int, int]]) -> None:
        '''
        Args:
        - stocks: symbols to get distributions for
        - n_days: calendar days of distribution rows to keep
        - macds: (fast, slow, signal) of every account's MACD; each gets a
          trend column (``mod_utils.trend_col``), looked up with the
          direction column (``mod_utils.direction_col``) of the same params
        '''
        self.stocks = stocks
        self.first_kept = pd.Timestamp(TOMORROW - timedelta(n_days))
        self.start = str(TOMORROW - timedelta(n_days + MACD_WARMUP_DAYS))
        self.macds = macds

    def get_next_day_distributions(self) -> pd.DataFrame:
        self.data = (
            Loader(self.stocks, self.start, str(TOMORROW), verbose=True)
            .download()
            .rename(columns={'Adj Close': 'AdjClose'}))
        distr_dfs = []
        for stock in self.stocks:
            df = self._get_next_day_distribution(stock)
            if df is not None:
                distr_dfs.append(df)
        distr_df = pd.concat(distr_dfs, axis=1)
        dates = self.data[('Date', '')].reindex(distr_df.index)
        return distr_df[(dates >= self.first_kept).to_numpy()]

    def _get_next_day_distribution(self, stock_name):
        stock = self._get_stock_data(stock_name)
        if stock is None:
            return None
        next_high = stock.High.shift(-1)
        next_low = stock.Low.shift(-1)
        trends = {
            trend_col(stock_name, macd): get_macd(stock, *macd, up_down=True)
            for macd in self.macds}
        return pd.DataFrame({
            **trends,
            f'{stock_name}_high_mult': next_high / stock.Close,
            f'{stock_name}_low_mult': next_low / stock.Close,
            # volatility as of that close, to normalize the next-day move
            f'{stock_name}_vol': true_range_volatility(
                stock.High, stock.Low, stock.Close)})

    def _get_stock_data(self, stock):
        try:
            sub = self.data.loc[
                :, [x for x in list(self.data) if x[1] == stock]]
            first_val = sub.Value[stock][sub.Value[stock].notnull()].index[0]
            sub = sub.loc[first_val:, :]
            sub.columns = sub.columns.to_series().apply(lambda x: x[0])
            sub.fillna(method='ffill', inplace=True)
            return sub
        except:
            print(f'Error getting stock data for {stock}')
            return None
