#!/usr/bin/env python3
from datetime import datetime, timedelta
import json
import os
from pprint import pprint

import numpy as np
import pandas as pd

from ask_bid_determination import NextDayMultiplier
import best_stocks_by_sortino
from holdings_loading import HoldingsLoader
from stock_holdings_updating import StockHoldingsUpdater
from stock_metrics_calculating import StockMetricsCalculator
from mod_utils import alert, direction_col, trend_col
from transacting import TransactionDeterminer


MAIN_START = ['beginning', 'transactions', 'metrics', 'transactions2'][0]

# Daily inputs:
FID_VALUE =   291632  # [261288, 317208]
ET_VALUE =    243124  # [227110, 243467]
SCHWAB_VALUE = 34947  # [ 33814,  36901]
SIM1_VALUE =  204782
SIM2_VALUE =  187113
SIM3_VALUE =  163981
SIM4_VALUE =  213998
SIM5_VALUE =  234245
DM_VALUE   =   68169  # [ 53420,  70106] 66989 soy
BEST_SIM = 4  # update daily
SECOND_BEST_SIM = 1
# n weeks needed: 15 / 37 days - shrink 1 if new; expand 2 if same (or 2nd)
# min 30 days
#      1st 2nd 3rd
#      3   2   1     #  points
# 1 -  1   4  10 wk  #  since other
# 2 -  0   0   0 wk
# 3 -  0   0   0 wk
# 4 -  5  10   0 wk
# 5 -  9   1   5 wk
'''
w <- c(3, 2, 1)
M <- matrix(c(1,0,0,5,9, 4,0,0,10,1, 10,0,0,0,5), nrow=5)
M %*% w
'''


#                     mine,   sp,     nas,    dow,    rus
fracs     = np.array([1.0000, 1.0000, 1.0000, 1.0000, 0.7217])
f_weights = np.array([0.3,    0.25,   0.25,   0.1,    0.1])
#THUMB_FRAC = 0.47  # 1 = no thumb (current min: 50, current max: 88)
base_frac_in = np.dot(fracs, f_weights)
frac_in = 1 #THUMB_FRAC * base_frac_in
FRAC_IN = min(base_frac_in, frac_in)
print('base frac:', base_frac_in, 'FRAC:', FRAC_IN)

TODAY = datetime.now().date()
TOMORROW = TODAY + timedelta(1)
INDICES = ['^GSPC', '^NYA', '^IXIC']
START = '1965-01-01'
HOME = os.environ['HOME']
DOWNLOADS = f'{HOME}/Downloads'

NEXT_DAY_DISTRIB_WINDOW = 750
PCT_TO_TRADE_DAILY = 1.
N_STATE_BASED_STOCKS = 100
# increase values if trying to increase prob of on/offloading
P_STATS0_BUY = {
    'et':     {'buy': 0.01, 'sell': 0.01},  # incr by 4
    'fid':    {'buy': 0.01, 'sell': 0.01},  #         4
    'schwab': {'buy': 0.01, 'sell': 0.01},  #         4
    'sim1':   {'buy': 0.01, 'sell': 0.01},  #         4 adelaide 2024
    'sim2':   {'buy': 0.01, 'sell': 0.01},  #         3 aei
    'sim3':   {'buy': 0.01, 'sell': 0.01},  #         4 simsims
    'sim4':   {'buy': 0.01, 'sell': 0.01},  #         3 sim3
    'sim5':   {'buy': 0.01, 'sell': 0.01},  #         5 simz
    'dm':     {'buy': 0.01, 'sell': 0.01}}  # static

# weights: RSI, fair_val_mlt, geom
# sortino_scaled_exp is the sizing exponent at a status of zero shape: sizing
# uses status_scaled minus the scaling's constant (linear intercept,
# quadratic -5 * negpos), so the two no longer overlap. Values converted on
# 2026-12-20 (old exp + that constant) so sizing is unchanged.
PARAMS = {
    'et': {
        'buy_level': 4.1458,
        'macd': (93, 94, 39),
        'max_prop_per_stock': 0.0836,
        'scaling': {'center': 0.7001, 'method': 'quadratic', 'negpos': 1},
        'sell_level': 4.5059,
        'sortino_scaled_exp': -0.3558,
        'status_weights': [206.163, 34.801, 1.0]},
    'fid': {
        'buy_level': 4.1756,
        'macd': (107, 108, 47),
        'max_prop_per_stock': 0.0882,
        'scaling': {'center': 0.7383, 'method': 'quadratic', 'negpos': 1},
        'sell_level': 4.6625,
        'sortino_scaled_exp': -0.3959,
        'status_weights': [21013.859, 4181.844, 1.0]},
    'schwab': {
        'status_weights': [1, 1, 1.1],
        'sortino_scaled_exp': 4.1,
        'max_prop_per_stock': 0.01,
        'scaling': {'method': 'tan', 'scaler': 0.6},
        'buy_level': 5,
        'sell_level': 5,
        'macd': (60, 90, 80)},
    'sim1': {
        'buy_level': 4.1458,
        'macd': (93, 94, 39),
        'max_prop_per_stock': 0.0836,
        'scaling': {'center': 0.7001, 'method': 'quadratic', 'negpos': 1},
        'sell_level': 4.5059,
        'sortino_scaled_exp': -0.3558,
        'status_weights': [206.163, 34.801, 1.0]},
    'sim2': {
        'buy_level': 4.1756,
        'macd': (107, 108, 47),
        'max_prop_per_stock': 0.0882,
        'scaling': {'center': 0.7383, 'method': 'quadratic', 'negpos': 1},
        'sell_level': 4.6625,
        'sortino_scaled_exp': -0.3959,
        'status_weights': [21013.859, 4181.844, 1.0]},
    'sim3': {
        'buy_level': 4.6648,
        'macd': (92, 106, 48),
        'max_prop_per_stock': 0.0907,
        'scaling': {'center': 0.5885, 'method': 'quadratic', 'negpos': 1},
        'sell_level': 4.8702,
        'sortino_scaled_exp': -0.2268,
        'status_weights': [184.672, 29.168, 1.0]},
    'sim4': {
        'buy_level': 3.9156,
        'macd': (72, 80, 44),
        'max_prop_per_stock': 0.1572,
        'scaling': {'center': 0.7444, 'method': 'quadratic', 'negpos': 1},
        'sell_level': 5.5817,
        'sortino_scaled_exp': -0.4836,
        'status_weights': [328.779, 44.38, 1.0]},
    'sim5': {
        'buy_level': 4.2878,
        'macd': (74, 78, 44),
        'max_prop_per_stock': 0.1536,
        'scaling': {
            'intercept': 6.833,
            'method': 'linear',
            'slope': -13.6394},
        'sell_level': 6.0669,
        'sortino_scaled_exp': -0.8006,
        'status_weights': [703.234, 29.886, 1.0]}}

PARAMS['dm'] = PARAMS['et']

# File paths
DATA = './data'
CURRENT_STOCKS = f'{DATA}/current_stocks.json'
SORTINOS = f'{DATA}/sortinos.csv'
BEST_STOCKS = f'{DATA}/best_stocks.csv'
NEXT_DAY_DISTRIBUTIONS = f'{DATA}/next_day_distributions.csv'
STOCK_METRICS = f'{DATA}/stock_metrics.csv'
TRANSACTIONS = f'{DATA}/transactions.csv'


def main(start='beginning'):
    make_sure_files_downloaded()
    holdings = HoldingsLoader().load()
    current_stocks = load_current_stocks()
    stock_set = set(holdings.index)
    for stock_group in current_stocks.values():
        stock_set |= set(stock_group)
    if start == 'beginning':
        best_stocks = best_stocks_by_sortino.get_best_stocks(
            outpath=SORTINOS, manual_symbols=stock_set)
        best_stocks.to_csv(BEST_STOCKS)
    else:
        best_stocks = pd.read_csv(BEST_STOCKS, index_col=0)
        best_stocks.index = pd.to_datetime(best_stocks.index)
    transactions = pd.read_csv(TRANSACTIONS, index_col=0)
    # save backup
    transactions.to_csv(TRANSACTIONS.replace('.csv', '_bk.csv'), index=False)
    transactions = update_current_holdings(transactions, holdings)
    current_stocks, transactions = update_current_stocks(
        current_stocks, list(best_stocks.columns), transactions)
    print('\n\nBEGINNING COMPLETE\n\n')
    if (start in ['beginning', 'transactions']
            or lacks_columns(
                NEXT_DAY_DISTRIBUTIONS, required_next_day_cols())):
        get_next_day_distributions(stock_set)
    next_day_distributions = pd.read_csv(NEXT_DAY_DISTRIBUTIONS)
    print('\n\nTRANSACTIONS COMPLETE\n\n')
    if (start in ['beginning', 'transactions', 'metrics']
            or lacks_columns(STOCK_METRICS, required_metrics_cols())):
        get_stock_metrics(stock_set)
    print('\n\nMETRICS COMPLETE\n\n')
    stock_metrics = pd.read_csv(STOCK_METRICS, index_col=0)
    stock_metrics = join_metrics_and_transactions(stock_metrics, transactions)
    for col in holdings.columns:
        stock_metrics[col] = holdings[col]
        stock_metrics[col].fillna(0, inplace=True)
    print_buy_sell_statuses()
    transactions = get_transactions(stock_metrics, next_day_distributions)
    transactions.sort_index().to_csv(TRANSACTIONS)
    print(f'Saved data to {TRANSACTIONS}')
    update_sim_vals()

    
def make_sure_files_downloaded():
    downloads = sorted(
        [x for x in os.listdir(DOWNLOADS) if x.endswith('.csv')])
    print('DOWNLOADS:', DOWNLOADS)
    print('Downloads:', downloads)
    for file_start, name in zip(
            ['PCRA', 'Portfolio_Positions', 'Positions', 'Positions(1)'],
            ['schwab', 'fidelity', 'etrade (mine)', 'etrade (dm)']):
        found = False
        for f in downloads:
            if f.startswith(file_start):
                found = True
                continue
        if not found:
            raise RuntimeError(
                f'File {name}, starting with {file_start} not found')
    sims = [x for x in downloads if x.startswith('Holdings')]
    if len(sims) != 5:
        raise RuntimeError('One or more simulation download missing.')


def load_current_stocks():
    print('Loading current stock lists...')
    with open(CURRENT_STOCKS, 'r') as f:
        current_stocks = json.load(f)
    return current_stocks


def update_current_holdings(transactions, holdings):
    update_cols = holdings.columns
    transactions.drop(columns=update_cols, inplace=True)
    transactions = pd.concat([holdings, transactions], axis=1)
    transactions[update_cols] = transactions[update_cols].fillna(0)
    return transactions


def update_current_stocks(current_stocks, best_stocks, transactions):
    print('Updating current stock lists...')
    current_stocks, transactions = StockHoldingsUpdater(
        current_stocks, best_stocks, transactions
    ).update_current_stocks()
    return current_stocks, transactions


def get_next_day_distributions(current_stocks):
    print('Getting next-day distributions...')
    stocks = ['^GSPC']
    stocks += list(current_stocks) 
    next_day_distributions = (
        NextDayMultiplier(
            sorted(stocks),
            n_days=NEXT_DAY_DISTRIB_WINDOW,
            macds=account_macds())
        .get_next_day_distributions())
    next_day_distributions.to_csv(NEXT_DAY_DISTRIBUTIONS, index=False)
    print(f'Saved next-day distributions to {NEXT_DAY_DISTRIBUTIONS}')


def get_stock_metrics(current_stocks):
    print('Getting stock metrics...')
    stocks = list(current_stocks)
    metrics = StockMetricsCalculator(
        sorted(stocks),
        years_of_data=10,
        macds=account_macds()
    ).get_metrics()
    metrics.to_csv(STOCK_METRICS, index=False)
    print('Metrics saved to', STOCK_METRICS)


def account_macds() -> list[tuple[int, int, int]]:
    """The distinct MACD params of all accounts."""
    return sorted({tuple(params['macd']) for params in PARAMS.values()})


def required_next_day_cols() -> list[str]:
    """Columns the next-day distributions need that older CSVs may lack:
    the MACD trends and the volatility (checked on ^GSPC, which is always
    included)."""
    return ([trend_col('^GSPC', macd) for macd in account_macds()]
            + ['^GSPC_vol'])


def required_metrics_cols() -> list[str]:
    """Columns the stock metrics need that older CSVs may lack: the MACD
    directions, the Sortino's history length and the volatility."""
    return ([direction_col(macd) for macd in account_macds()]
            + ['sortino_years', 'volatility'])


def lacks_columns(path: str, columns: list[str]) -> bool:
    """True (with a warning) if the CSV at path is missing or lacks any of
    columns, e.g. after a new 'macd' was pasted into PARAMS, so the stage
    that writes it must be rerun.
    """
    if not os.path.exists(path):
        missing = columns
    else:
        missing = sorted(set(columns) - set(pd.read_csv(path, nrows=0)))
    if missing:
        print(alert(f'{path} lacks {missing[:3]}...: rebuilding it'))
    return bool(missing)


def join_metrics_and_transactions(stock_metrics, transactions):
    drop = set(transactions.columns) & set(stock_metrics.columns)
    out = pd.concat(
        [stock_metrics, transactions.drop(columns=drop)],
        axis=1)
    fill_0 = [
        'et', 'rollover', 'roth', 'simple', 'fid', 'schwab', 'dm', 'sim1',
        'sim2', 'sim3', 'owned', 'inEt', 'inFid']
    fill_1 = ['in_self_managed', 'currentlyActive']
    out[fill_0] = out[fill_0].fillna(0)
    out[fill_1] = out[fill_1].fillna(1)
    return out


def print_buy_sell_statuses(account=None):
    buy_levels = {k: PARAMS[k]['buy_level'] for k in PARAMS}
    sell_levels = {k: PARAMS[k]['sell_level'] for k in PARAMS}
    for portfolio, data in P_STATS0_BUY.items():
        if account is not None and portfolio != account:
            continue
        print()
        print('-' * 25)
        print(portfolio)
        print('-' * 25)
        # TODO: clean up -- do not need to get both
        for action, prob in data.items():
            thresh_b, buy_frac_b, sell_frac_b = get_threshold(
                buy_levels[portfolio], prob)
            thresh_s, buy_frac_s, sell_frac_s = get_threshold(
                sell_levels[portfolio], prob)
            direction = 'above'
            if action == 'sell':
                thresh = thresh_s
                thresh *= -1
                buy_frac = buy_frac_s
                sell_frac = sell_frac_s
                direction = 'below'
            else:
                thresh = thresh_b
                buy_frac = buy_frac_b
                sell_frac = sell_frac_b
            print(
                f'  {action}: {thresh:.4f} and {direction} '
                f'({buy_frac if action == "buy" else sell_frac:.4f})')
    print()


def get_threshold(max_init, current):
    diff = int(100 * (1 - 0.01))
    probs = np.linspace(0.01, 1, diff + 1)
    thresh = np.linspace(max_init, -5, diff + 1)
    buy_frac = np.linspace(1, 1.25, diff + 1)
    sell_frac = np.linspace(1, 0.75, diff + 1)
    ERR = 0.00001
    for i in range(diff + 1):
        if abs(probs[i] - current) < ERR:
            return thresh[i], buy_frac[i], sell_frac[i]
    raise RuntimeError('Should be unreachable')


def get_transactions(stock_metrics, next_day_distributions):
    print('Determining transactions...')
    determiner = TransactionDeterminer(
        stock_metrics, next_day_distributions, FRAC_IN, P_STATS0_BUY, PARAMS)
    determiner.compile_data()
    for account, amt in zip(
            ['et', 'fid', 'sim1', 'sim2', 'sim3', 'sim4', 'sim5', 'dm'],
            [ET_VALUE, FID_VALUE, SIM1_VALUE, SIM2_VALUE, SIM3_VALUE, SIM4_VALUE,
             SIM5_VALUE, DM_VALUE]):
        print('\n\n' + '=' * 50)
        print(f'{account.upper()} Transactions')
        print('=' * 50)
        print_buy_sell_statuses(account)
        determiner.get_target_amounts(account, amt)
        determiner.get_bid_ask_prices(account)
        determiner.get_n_shares_to_buy_or_sell(account)
        # total dollars that should be invested as of today
        invested_amt = amt * FRAC_IN
        # ideal amount ($) to buy/sell today
        daily_transaction_amt = PCT_TO_TRADE_DAILY * amt
        determiner.list_transactions(
            account, invested_amt, daily_transaction_amt, amt)
        print()
    return determiner.df


def update_sim_vals():
    n_sims = len([k for k in PARAMS.keys() if k.startswith('sim')])
    sim1 = PARAMS[f'sim{BEST_SIM}']
    sim2 = PARAMS[f'sim{SECOND_BEST_SIM}']
    out = {'sim1': sim1, 'sim2': sim2}
    for i in range(2, n_sims):
        # Take 2 mutated from best and 1 mutated from second best
        base = sim1 if i in (2, 3) else sim2
        out[f'sim{i + 1}'] = mutate(base)
    pprint(out)


def mutate(base: dict) -> dict:
    """Return a randomly mutated copy of one account's PARAMS entry."""
    return {
        'status_weights': update_status_weights(base['status_weights']),
        'sortino_scaled_exp': update_sortino_scaled_exp(
            base['sortino_scaled_exp']),
        'max_prop_per_stock': update_max_prop_per_stock(
            base['max_prop_per_stock']),
        'scaling': update_scaling(base['scaling']),
        'buy_level': update_level(base['buy_level']),
        'sell_level': update_level(base['sell_level']),
        'macd': update_macd(base['macd'])}

    
def update_status_weights(current):
    a = np.array(current)
    factors = np.random.normal(scale=0.4, loc=1, size=len(current))
    factors = np.clip(factors, 0.01, 2)
    a *= factors
    a /= a.min()
    return list(a.round(3))


def update_sortino_scaled_exp(current):
    SD = 0.4
    # the old floor of 1 less the quadratic offset of 5 (most sims' scaling),
    # so the converted current values stay inside the searched range
    MIN = -4
    a = current + np.random.normal(scale=SD)
    return max(round(a, 4), MIN)


def update_max_prop_per_stock(current):
    MIN = 0.005
    MAX = 0.2
    SD = 0.02
    prop = current + np.random.normal(scale=SD)
    return max(min(round(prop, 4), MAX), MIN)


def update_scaling(scaling):
    method = scaling['method']
    i = ['linear', 'quadratic', 'tan'].index(method)
    ps = np.array([1., 1., 1.])
    ps[i] *= 2
    ps = ps / ps.sum()
    out_method = np.random.choice(['linear', 'quadratic', 'tan'], p=ps)
    if out_method != method:
        scaling = None
    return {
        'linear': update_linear_scaling,
        'quadratic': update_quadratic_scaling,
        'tan': update_tan_scaling
    }[out_method](scaling)


def update_linear_scaling(scaling):
    if scaling is None:
        intercept = round(np.random.uniform(-10, 10), 4)
        slope = round(np.random.uniform(-20, 20), 4)
    else:
        intercept = round(np.random.normal(scaling['intercept'], scale=1), 4)
        slope = round(np.random.normal(scaling['slope'], scale=1), 4)
    return {'method': 'linear', 'intercept': intercept, 'slope': slope}


def update_quadratic_scaling(scaling):
    if scaling is None:
        negpos = np.random.choice([-1, 1])
        center = round(np.random.uniform(0, 1), 4)
    else:
        negpos = scaling['negpos']
        flip = np.random.choice([True, False], p=[0.1, 0.9])
        if flip:
            negpos *= -1
        center = round(np.random.normal(scaling['center'], scale=0.1), 4)
    return {'method': 'quadratic', 'negpos': negpos, 'center': center}
                       

def update_tan_scaling(scaling):
    if scaling is None:
        scaler = np.random.normal(0.6, scale=0.05)
    else:
        scaler = scaling['scaler']
        factor = np.random.normal(loc=1, scale=0.1)
        scaler *= factor
    return {'method': 'tan', 'scaler': round(scaler, 4)}


def update_level(level):
    MIN = 1  # near 0 the buy/sell probability slope becomes a step
    factor = np.random.normal(loc=1, scale=0.1)
    level *= factor
    return max(round(level, 4), MIN)


def update_macd(macd):
    factor = 0.2
    lower = 1 - factor 
    upper = 1 + factor
    fast, slow, signal = (
        max(int(round(np.random.uniform(lower*m, upper*m))), 1) for m in macd)
    slow = max(slow, fast + 1)  # MACD needs fast EMA shorter than slow
    return fast, slow, signal


if __name__ == '__main__':
    main(MAIN_START)
