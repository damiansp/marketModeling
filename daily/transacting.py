import numpy as np
import pandas as pd

from mod_utils import direction_col, red, trend_col


SELL_ALL_AT = 8  # when scales value hist this number, cash out 100%
# below this much history the status percentiles (RSI, fair value, geomean)
# are ranked over too few days to mean anything
MIN_STATUS_YEARS = 1


class TransactionDeterminer:
    def __init__(
            self, metrics, next_day_distributions, frac_in, p_stats0_buy,
            params):
        self._df = metrics
        self._df.to_csv
        self.next_day_distributions = next_day_distributions
        self.frac_in = frac_in
        self.p_stats0_buy = p_stats0_buy
        self.params = params
        self.orders = []  # (symbol, q, limit price) for each printed order

    @property
    def df(self):
        return self._df

    def compile_data(self):
        print('\n\n     NOTE: setting all "in" fields to 1\n\n')
        ins = ['inEt', 'inFid', 'in_self_managed', 'currentlyActive']
        self._df[ins] = 1
        self._df.loc[self._df.price < 2, ins] = 0
        self._df.loc[self._df.sortino_years < MIN_STATUS_YEARS, ins] = 0
        self._add_status()
        self._add_scaled_sortinos()
        self._get_status_weights()
        sims = [k for k in self.params.keys() if k.startswith('sim')]
        for portfolio in ['et', 'fid', 'schwab', 'dm'] + sims:
            self._get_proportions(portfolio)

    def _add_status(self):
        for portfolio, params in self.params.items():
            print('portfolio:', portfolio)
            weights = params['status_weights']
            print('weights:', weights)
            self._df[f'{portfolio}_status'] = self._get_weighted_harmonic_mean(
                weights, 'RSI', 'fair_value_mult', 'geomean')
            scaling = params['scaling']
            method = scaling['method']
            x = self._df[f'{portfolio}_status'].copy()
            self._df[f'{portfolio}_status_scaled'] = {
                'tan': self._scale_tan,
                'linear': self._scale_linear,
                'quadratic': self._scale_quadratic
            }[method](x, scaling)
            # sizing gets only the shape: its level is sortino_scaled_exp
            self._df[f'{portfolio}_status_shape'] = (
                self._df[f'{portfolio}_status_scaled']
                - self._scaling_offset(scaling))

    def _get_weighted_harmonic_mean(self, weights, *cols):
        s_w = sum(weights)
        denom = 0
        for w, col in zip(weights, cols):
            denom += (w / self._df[col])
        return s_w / denom

    @staticmethod
    def _scale_tan(x, scaling):
        scaler_scalar = scaling['scaler']
        y = scaler_scalar * np.tan(3 * (1 - x) - 1.5)
        return y

    @staticmethod
    def _scale_linear(x, scaling):
        intercept = scaling['intercept']
        slope = scaling['slope']
        y = intercept + slope * x
        return y
    
    @staticmethod
    def _scale_quadratic(x, scaling):
        negpos = scaling['negpos']  # 1 or -1
        if negpos not in [-1, 1]:
            raise ValueError('negpos must be 1 or -1')
        center = scaling['center']
        exponent = scaling.get('exponent', 2)
        # 6.32455: makes parabola have height of 10 for center +- 0.5
        y = negpos * ((6.32455 * (x - center))**exponent - 5)
        return y                

    @staticmethod
    def _scaling_offset(scaling: dict) -> float:
        """The constant term of a scaling: the scaled status where its
        x-dependent part is 0 (tan has none)."""
        method = scaling['method']
        if method == 'linear':
            return scaling['intercept']
        if method == 'quadratic':
            return -5 * scaling['negpos']
        return 0.

    def _add_scaled_sortinos(self):
        self._df['sortino_shrunk'] = self._shrink_sortinos(
            self._df.sortino, self._df.sortino_years)
        lower = self._df.sortino_shrunk.quantile(q=0.02)
        upper = self._df.sortino_shrunk.quantile(q=0.98)
        self._df['sortino_capped'] = self._df.sortino_shrunk.clip(
            lower, upper)
        min_capped = self._df.sortino_capped.min()
        self._df['sortino_scaled'] = (self._df.sortino_capped - min_capped + 1)

    @staticmethod
    def _shrink_sortinos(sortino: pd.Series, years: pd.Series) -> pd.Series:
        """Pull each Sortino toward the median by the share of the metrics
        window its history is missing.

        A Sortino estimated over T years has a standard error of about
        1/sqrt(T), so a stock with a short history would otherwise get the
        weight of the best long-history stocks by chance. Stocks with the
        full window (the longest ``years``) are unchanged.
        """
        weight = (years / years.max()).clip(upper=1)
        median = sortino.median()
        return median + weight * (sortino - median)

    def _get_status_weights(self):
        for portfolio in self.params:
            self._df[f'{portfolio}_sortino_adj_status'] = (
                self._df.sortino_scaled
                ** self._df[f'{portfolio}_status_shape'])

    def _get_proportions(self, portfolio):
        print(f'Getting proportions for {portfolio}...')
        params = self.params[portfolio]
        in_portfolio = {
            'et': 'inEt',
            'fid': 'inFid',
            'schwab': 'in_self_managed',
            'dm': 'inFid'
        }.get(portfolio, 'in_self_managed')
        EXP = float(params['sortino_scaled_exp'])
        self._df = self._df[self._df['sortino_scaled'].notnull()]
        self._df['sortino_scaled'] = (
            self._df['sortino_scaled'].astype('float64'))
        print('\n\nsortino scaled:')
        print(self._df['sortino_scaled'])
        print(self._df['sortino_scaled'].dtype)
        print('EXP:', EXP, type(EXP))
        try:
            prop = (
                (self._df['sortino_scaled'] ** EXP)
                * self._df[f'{portfolio}_sortino_adj_status']
                * self._df[in_portfolio]
                * self._df.currentlyActive)
        except:
            self._df.to_csv('~/Desktop/test.csv', index=True)
            print('Values:')
            check = self._df[
                ['sortino_scaled', f'{portfolio}_sortino_adj_status',
                 in_portfolio, 'currentlyActive']]
            print(check)
            print(check.dtypes)
            raise
        max_prop = params['max_prop_per_stock']
        self._df[f'{portfolio}_norm'] = self._rescale_props(prop, max_prop)
        
    @staticmethod
    def _rescale_props(prop, max_prop=0.05):
        prop_sum = prop.sum()
        prop  = prop / prop_sum
        i = 1
        print('Rescaling proportions to limit to max')
        while prop.max() > max_prop:
            prop = prop.clip(upper=0.99*max_prop)
            prop = prop / prop.sum()
            i += 1
            if (i > 100):
                break
        print(f'Actual max prop before clipping: {prop.max():.4f}')
        return prop.clip(upper=max_prop)

    def get_target_amounts(self, account, amount):
        print(f'Getting target amounts for {account}...')
        self._df[f'{account}_target'] = (
            amount * self.frac_in * self._df[f'{account}_norm'])
        self._df[f'{account}_diff'] = (
            self._df[f'{account}_target'] - self._df[account])

    def get_bid_ask_prices(self, account):
        print(f'Getting bid and ask prices for {account}...')
        buy_level = self.params[account]['buy_level']
        sell_level = self.params[account]['sell_level']
        bid_ask_multiplier = (
            self
            ._df[[direction_col(self.params[account]['macd']),
                  f'{account}_status_scaled',
                  f'{account}_diff',
                  'volatility']]
            .apply(
                lambda row: self._get_bid_ask(
                    row, account, buy_level, sell_level), axis=1))
        self._df[f'{account}_bid_ask'] = bid_ask_multiplier * self._df.price

    def _get_bid_ask(self, row, account, buy_level, sell_level):
        try:
            distr = self._get_status_distribution(row, account)
            if distr is None:
                return np.nan
            q = self._get_bid_ask_quantile_from_status_scaled(
                row[f'{account}_status_scaled'],
                account,
                buy_level,
                sell_level,
                row[f'{account}_diff'])
            # make sure q on [0.01, 0.99]
            if q < 0.01:
                q = 0.01
            elif q > 0.99:
                q = 0.99
            try:
                # quantile of the move in volatility units, at today's
                # volatility
                multiplier = 1 + distr.quantile(q=q) * row.volatility
            except ValueError:
                multiplier = np.nan
            return multiplier
        except:
            print('row:')
            print(row)
            print('acct:', account)
            distr = self._get_status_distribution(row, account)
            print('distr:')
            print(distr)
            print(
                red(
                    'Notice: this error sometimes due to bad data from Yahoo. '
                    'Just retry.'))
            raise

    def _get_status_distribution(self, row, account):
        symbol = row.name
        macd = self.params[account]['macd']
        trend = row[direction_col(macd)]
        high_low = 'low' if row[f'{account}_diff'] > 0 else 'high'
        try:
            rows = self.next_day_distributions.loc[
                self.next_day_distributions[trend_col(symbol, macd)] == trend]
            # next-day move in units of the volatility at the time
            distr = (rows[f'{symbol}_{high_low}_mult'] - 1) / rows[
                f'{symbol}_vol']
            distr = distr[np.isfinite(distr)]
        except KeyError:
            distr = None
        return distr

    def _get_bid_ask_quantile_from_status_scaled(
            self, status, account, buy_level, sell_level, diff):
        # Prob of which buy/sell should happen given neutral status (0)
        #P_STATUS0_BUY = {'et': 0.3, 'fid': 0.4, 'schwab': 0.5}[account]
        P_STATUS0_BUY = self.p_stats0_buy[account]
        #             P(buy/sell) at state =
        # p_stat0_buy     0      1      2      3      4     5
        #       0.01   0.01   0.20   0.39   0.57   0.76  0.95
        #       0.02   0.02   0.21   0.39   0.58   0.76  0.95
        #       0.05   0.05   0.23   0.41   0.59   0.77  0.95
        #       0.10   0.10   0.27   0.44   0.61   0.78  0.95
        #       0.20   0.20   0.35   0.50   0.65   0.80  0.95
        #       0.50   0.50   0.59   0.68   0.77   0.86  0.95
        MIN_P = 0.03  # p(buy | strong sell sig) or vice versa
        MAX_P = 0.97  # p(buy | strong buy sig)  ...
        P_STATUS0 = (
            P_STATUS0_BUY['buy'] if diff >= 0 else 1 - P_STATUS0_BUY['sell'])
        # outside [MIN_P, MAX_P] the slopes below would change sign
        P_STATUS0 = min(max(P_STATUS0, MIN_P), MAX_P)
        level = buy_level if diff >= 0 else sell_level
        # Piecewise linear interpolation: y = mx + b: b = P_STATUS_0
        # rise = P_STATUS0 - MIN if negative status (sell signal)
        # rise = MAX - P_STATUS0 if + status (buy signal)
        rise = P_STATUS0 - MIN_P if status <= 0 else MAX_P - P_STATUS0
        m = rise / level  # level: status as which prob reaches 1
        q = m*status + P_STATUS0
        q = min(max(q, MIN_P), MAX_P)
        return q

    def get_n_shares_to_buy_or_sell(self, account):
        print('Determining ideal number of shares to buy/sell...')
        self._df[f'{account}_nshares'] = (
            self._df[f'{account}_diff'] / self._df[f'{account}_bid_ask'])
        self._df[f'{account}_nshares'].replace(
            [np.inf, -np.inf, np.nan], 0, inplace=True)
        self._df[f'{account}_nshares'] = (
            self._df[f'{account}_nshares'].round().astype(int))

    def list_transactions(
            self, account, invested_amt, daily_transaction_amt, total_amt):
        '''Determine the specific stocks and no. shares to buy/sell each day
        Args:
        - account (str): account name
        - invested_amt (float): total $ that should be invested as of today for
          <account>
        - daily_transaction_amt (float): ideal amt to buy/sell each day (may be
          more if % funds invested changes).
        - total_amt (float): total funds in <account>
        '''
        print('Getting transactions...')
        print(f'Total amount: {total_amt:,}')
        self._df['up_down'] = 1 * (self._df[f'{account}_diff'] > 0)
        err = self._df[f'{account}_diff'].sum()  # optimal amount to buy/sell
        print(
            f'Ideal invested amt: ${invested_amt:,.2f}\n'
            f'Currently off by: ${err:,.2f}\n'
            f'Ideal transaction amt: ${daily_transaction_amt:,.2f}')
        if abs(err) >= daily_transaction_amt:
            # all buys or all sells
            if err < 0:
                print('Just selling today\n')
                self._handle_transactions(account, err, 'sell', 'curr')
            else:
                print('Just buying today\n')
                self._handle_transactions(account, err, 'buy', 'curr')
        else:
            print('Buying and selling today\n')
            primary = abs(err)
            remainder = daily_transaction_amt - primary
            primary += remainder / 2
            secondary = remainder / 2
            if err <= 0:
                # primary is sell
                self._handle_transactions(account, primary, 'sell', 'curr')
                print()
                self._handle_transactions(account, secondary, 'buy', 'opp')
            else:
                # primary is buy
                self._handle_transactions(account, primary, 'buy', 'curr')
                print()
                self._handle_transactions(account, secondary, 'sell', 'opp')

    def _handle_transactions(self, account, err, transaction_type, curr_opp):
        nshares = self._df[f'{account}_nshares']
        status = self._df[f'{account}_status_scaled'] / SELL_ALL_AT
        # fraction of nshares to trade: grows with status that agrees with the
        # trade's direction (+ for buys, - for sells), 0 if status opposes it
        frac = (np.sign(nshares) * status * status.abs()).clip(
            lower=0, upper=1)
        self._df[f'{account}_q'] = frac * nshares
        # $ actually ordered: the rounded q shares, not the full nshares
        self._df['exact_amt'] = (
            self._df[f'{account}_q'].round() * self._df[f'{account}_bid_ask'])
        self._sort_by_transaction_order(transaction_type, account)
        cum = self._df.exact_amt.cumsum()
        for i, (trans_total, symbol, shares, q, bid_ask, status) in enumerate(
                zip(
                    cum,
                    self._df.index,
                    self._df[f'{account}_nshares'],
                    self._df[f'{account}_q'],
                    self._df[f'{account}_bid_ask'],
                    self._df[f'{account}_status_scaled'])):
            if shares == 0:
                continue
            if ((transaction_type == 'buy' and shares > 0)
                or (transaction_type == 'sell' and shares < 0)):
                print(
                    f'{transaction_type.title():4s} {shares:+4d} -> {q:4.0f} '
                    f'of {symbol:5s} at ${bid_ask:7,.2f} (Total: '
                    f'${abs(shares) * bid_ask:9,.2f}) '
                    f'Status: {status:+.3f}')
                self.orders.append((symbol, round(q), bid_ask))
            if abs(trans_total) >= abs(err):
                return

    def _sort_by_transaction_order(self, transaction_type, account):
        if transaction_type == 'sell':
            ascending = [True, True] #, True]
        elif transaction_type == 'buy':
            ascending = [False, False] #, False]
        else:
            raise ValueError('transaction_type must be "buy" or "sell"')
        ###
        self._df[f'{account}_sort_col'] = (
            self._df[f'{account}_q'].round() * self._df[f'{account}_bid_ask'])
        ###
        self._df.sort_values(
            #['up_down', f'{account}_sort_col', f'{account}_status_scaled'],
            #['up_down', f'{account}_diff'], ascending=ascending, inplace=True)
            ['up_down', f'{account}_status_scaled'],
            ascending=ascending,
            inplace=True)
           

        
