# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A personal daily stock-trading helper. Each run reads brokerage position exports, pulls market data, scores a universe of stocks, and prints per-account buy/sell orders (symbol, share count, limit price). It is a script, not a library: there is no build, lint config, or test suite.

`daily/` is a subdirectory of the `marketModeling` git repo (git root is `..`). Commits are routine snapshots ("wkly") that include the regenerated `data/*.csv` files alongside code.

## Running

```sh
cd daily && python3 entrypoint.py     # Python 3.11 via pyenv
```

- Must run from `daily/`: paths are relative (`./data`), and modules do `sys.path.append('..')` to import sibling packages `../utils` (`stock_loader.Loader`, `get_macd`) and `../yf_clone` (a vendored yfinance fork, imported as `yf_clone.yfinance as yf`). `stock_metrics_calculating.py` imports `yf_clone` without appending the path itself, so it relies on an earlier import having done so.
- Dependencies live in `../requirements.txt` (pandas, numpy, curl_cffi, …).
- Network-heavy: downloads prices for hundreds of symbols, throttled with sleeps; uses `multiprocessing` pools.
- All price downloads (the Sortino scan, `Loader`, `StockMetricsCalculator`) go through `../utils/price_cache.py`. It downloads each symbol's full history once per calendar day and keeps it in `../data/price_cache/<date>/<SYMBOL>.pkl`; earlier days' folders are deleted. A rerun on the same day uses cached prices (including that morning's partial bar if you ran during market hours). Delete today's folder to force a fresh download.

### Required inputs in `~/Downloads`
`make_sure_files_downloaded()` aborts unless these CSVs are present:
- `PCRA*` (Schwab), `Portfolio_Positions_<Mon-DD-YYYY>.csv` (Fidelity; today or tomorrow's date), `Positions.csv` (E*Trade, account `et`), `Positions(1).csv` (E*Trade, account `dm`)
- Exactly 5 `Holdings*.csv` files → `sim1`..`sim5` (paper-trading simulations)

`holdings_loading.py` **rewrites some of these download files in place** while cleaning them (E*Trade `--` rows, Fidelity trailing commas).

### Daily manual inputs (top of `entrypoint.py`)
Edited by hand before each run: `*_VALUE` account balances, `BEST_SIM` / `SECOND_BEST_SIM`, `fracs` (fraction invested signal), `P_STATS0_BUY`, and `PARAMS` per account. `MAIN_START` picks the resume stage.

## Pipeline (`entrypoint.main(start)`)

`start` ∈ `beginning` → `transactions` → `metrics` → `transactions2`; each later value skips the expensive earlier stages and reuses their cached CSV in `data/`.

1. **Holdings** — `HoldingsLoader` merges all broker/sim exports into one DataFrame indexed by symbol (columns `et`, `rollover`, `roth`, `simple`, `fid`, `schwab`, `dm`, `sim1..5`, `owned`).
2. **Universe** (`beginning` only) — `best_stocks_by_sortino.get_best_stocks` scores every symbol in `data/all_symbols.pkl` (produced by `../notebooks/stock_symbol_scrape.py`) plus held/watched symbols by long-run Sortino; keeps top 100 → `best_stocks.csv`, `sortinos.csv`.
   Stock quality is measured everywhere by the Sortino ratio (`mod_utils.sortino_ratio`: mean daily return over downside deviation, target 0), which replaced Sharpe; the tracked `data/sharpes.csv` is from before that change.
3. **Stock lists** — `StockHoldingsUpdater` maintains `data/current_stocks.json` groups (`stock_watcher`, `lingerers`, `best_weighted`). Stocks that drop out of the best list but are still owned become "lingerers" whose `in*` weights decay by `DECAY`. `transactions.csv` is backed up to `transactions_bk.csv` first.
4. **Next-day distributions** (`beginning`/`transactions`) — `NextDayMultiplier` records, per symbol and MACD trend state, historical next-day high/low as a multiple of close → `next_day_distributions.csv`.
5. **Metrics** (through `metrics`) — `StockMetricsCalculator` computes per stock: price, RSI percentile, volume-weighted "fair value" residual percentile, high/low geomean percentile, Sortino, and one MACD `<sim>_direction` column per sim's `macd` params → `stock_metrics.csv`.
6. **Transactions** — `TransactionDeterminer` (in `transacting.py`), per account:
   - status = weighted harmonic mean of RSI / fair_value_mult / geomean (`status_weights`), then scaled by `scaling.method` (`linear` | `quadratic` | `tan`)
   - target proportion ∝ `sortino_scaled ** sortino_scaled_exp` × status, capped at `max_prop_per_stock`; target $ = balance × `FRAC_IN` × proportion
   - limit price = a quantile of the next-day distribution, where the quantile comes from status vs. `buy_level`/`sell_level` and `P_STATS0_BUY`
   - prints orders and writes the full frame to `transactions.csv`
7. **Parameter evolution** — `update_sim_vals()` prints a new `PARAMS` set for sim1..sim5: the best and second-best sims are kept and the others are random mutations of them. It is a hand-run genetic search: the printed dict is pasted back into `PARAMS`, and sim performance is fed back through the `*_VALUE` / `BEST_SIM` inputs.

### Offline parameter search
`python3 param_searching.py [--n 20] [--years 3] [--seed S]` backtests the current sims plus `--n` candidates made with `entrypoint.mutate()`, in parallel, over one `--years` window that starts on a random date within the last 25 years (`--seed` fixes both the mutants and the window). It ranks them by Sortino ratio and prints the best as `PARAMS` entries. A `spy` row (buy SPY on day 1 and hold) is included as a benchmark. `backtesting.py` replays each day: it rebuilds the universe (top 100 by Sortino as of that day, plus `stock_watcher`, plus held stocks), the metrics and the next-day ranges using only data up to that day, then runs the unchanged `TransactionDeterminer` (it records orders in `.orders`). It places each order's `q` shares as a day limit order against the next day's prices. Each candidate is scored as sim1 (live trading uses only `sim1_direction`, so only sim1's `macd` matters). The symbol list is today's, so results carry survivorship bias. About 2 minutes per candidate for 3 years.

Account keys (`et`, `fid`, `schwab`, `dm`, `sim1`..`sim5`) are the join keys across holdings columns, `PARAMS`, `P_STATS0_BUY`, and the derived `<account>_status`, `_norm`, `_target`, `_diff`, `_bid_ask`, `_nshares` columns. `PARAMS['dm']` aliases `PARAMS['et']`. Adding an account means touching all of these, plus the hardcoded lists in `get_transactions` and `join_metrics_and_transactions`.

## Related code elsewhere in the repo
- `rstuff.sh` opens companion R scripts in `../R/` (`expectation40Year.R`, `algos.R`) used alongside the daily run.
- `../daily_old/` sits next to this directory (an earlier version of this pipeline).
