# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A personal daily stock-trading helper. Each run reads brokerage position exports, pulls market data, scores a universe of stocks, and prints per-account buy/sell orders (symbol, share count, limit price). It is a script, not a library: there is no build, lint config, or test suite.

`daily/` is a subdirectory of the `marketModeling` git repo (git root is `..`). Commits are routine snapshots ("wkly") that include the regenerated `data/*.csv` files alongside code.

## Running

```sh
cd daily && python3 entrypoint.py     # Python 3.11 via pyenv
```

- Must run from `daily/`: paths are relative (`./data`), and modules do `sys.path.append('..')` to import sibling packages `../utils` (`stock_loader.Loader`, `get_macd`) and `../yf_clone` (a vendored yfinance fork, imported as `yf_clone.yfinance as yf`). `stock_metrics_calculating.py` imports `utils` without appending the path itself, so it relies on an earlier import having done so.
- Dependencies live in `../requirements.txt` (pandas, numpy, curl_cffi, …).
- Network-heavy: downloads prices for hundreds of symbols, throttled with sleeps; uses `multiprocessing` pools.
- All price downloads (the Sortino scan, `Loader`, `StockMetricsCalculator`) go through `../utils/price_cache.py`. It downloads each symbol's full history once per calendar day and keeps it in `../data/price_cache/<date>/<SYMBOL>.pkl`; earlier days' folders are deleted. A rerun on the same day uses cached prices. Only finished bars are served: on a weekday, a history saved before 16:15 ET is served without that day's partial bar and is downloaded again after 16:15, so a mid-day run uses the previous close as the latest close. Delete today's folder to force a fresh download.

### Required inputs in `~/Downloads`
`make_sure_files_downloaded()` aborts unless these CSVs are present:
- `PCRA*` (Schwab), `Portfolio_Positions_<Mon-DD-YYYY>.csv` (Fidelity; today or tomorrow's date), `Positions.csv` (E*Trade, account `et`), `Positions(1).csv` (E*Trade, account `dm`)
- Exactly 5 `Holdings*.csv` files → `sim1`..`sim5` (paper-trading simulations)

`holdings_loading.py` **rewrites some of these download files in place** while cleaning them (E*Trade `--` rows, Fidelity trailing commas).

### Daily manual inputs (top of `entrypoint.py`)
Edited by hand before each run: `*_VALUE` account balances, `BEST_SIM` / `SECOND_BEST_SIM`, `fracs` (fraction invested signal), `P_STATS0_BUY`, and `PARAMS` per account. `MAIN_START` picks the resume stage.

## Pipeline (`entrypoint.main(start)`)

`start` ∈ `beginning` → `transactions` → `metrics` → `transactions2`; each later value skips the expensive earlier stages and reuses their cached CSV in `data/`, except that a stage is rerun if its CSV lacks a column the current `PARAMS` need: trend and direction columns are named by their MACD params, so a new `macd` forces a rebuild.

1. **Holdings** — `HoldingsLoader` merges all broker/sim exports into one DataFrame indexed by symbol (columns `et`, `rollover`, `roth`, `simple`, `fid`, `schwab`, `dm`, `sim1..5`, `owned`).
2. **Universe** (`beginning` only) — `best_stocks_by_sortino.get_best_stocks` scores every symbol in `data/all_symbols.pkl` (produced by `../notebooks/stock_symbol_scrape.py`) plus held/watched symbols by long-run Sortino; keeps top 100 → `best_stocks.csv`, `sortinos.csv`.
   Stock quality is measured everywhere by the Sortino ratio (`mod_utils.sortino_ratio`: mean daily return over downside deviation, target 0), which replaced Sharpe; the tracked `data/sharpes.csv` is from before that change.
3. **Stock lists** — `StockHoldingsUpdater` maintains `data/current_stocks.json` groups (`stock_watcher`, `lingerers`, `best_weighted`). Stocks that drop out of the best list but are still owned become "lingerers", until no longer owned; they are sized like any other stock. `transactions.csv` is backed up to `transactions_bk.csv` first.
4. **Next-day distributions** (`beginning`/`transactions`) — `NextDayMultiplier` records, per symbol, historical next-day high/low as a multiple of close, plus one MACD trend column per distinct account `macd` (`<SYM>_trend_<fast>_<slow>_<signal>`, see `mod_utils.trend_col`), with 4 years of EMA warm-up, and `<SYM>_vol`, the volatility at that close (`mod_utils.true_range_volatility`: exponentially weighted, span 20, average true range over the prior close) → `next_day_distributions.csv`.
5. **Metrics** (through `metrics`) — `StockMetricsCalculator` computes per stock: price, RSI percentile, volume-weighted "fair value" residual percentile, high/low geomean percentile, Sortino, and one MACD direction column per distinct account `macd` (`direction_<fast>_<slow>_<signal>`, see `mod_utils.direction_col`) → `stock_metrics.csv`. Each account's limit prices use the next-day rows whose trend (with its own `macd`) matches its direction.
6. **Transactions** — `TransactionDeterminer` (in `transacting.py`), per account:
   - status = weighted harmonic mean of RSI / fair_value_mult / geomean (`status_weights`), then scaled by `scaling.method` (`linear` | `quadratic` | `tan`)
   - stocks under $2 or with under a year of history (`MIN_STATUS_YEARS`) get no target
   - Sortino is first shrunk toward the median by the share of the 10-year metrics window its history covers (`sortino_years`), then capped at the 2nd/98th percentiles and shifted to `sortino_scaled` ≥ 1
   - target proportion ∝ `sortino_scaled ** (sortino_scaled_exp + status_shape)`, where `status_shape` is the scaled status minus the scaling's constant (linear `intercept`, quadratic −5·`negpos`), so `sortino_scaled_exp` alone sets the sizing level; capped at `max_prop_per_stock`; target $ = balance × `FRAC_IN` × proportion
   - limit price = close × (1 + q-quantile of past next-day moves in volatility units (`(mult − 1) / vol`) × today's `volatility`), so fill chances stay near q in calm and turbulent periods; q comes from status vs. `buy_level`/`sell_level` and `P_STATS0_BUY`
   - prints orders and writes the full frame to `transactions.csv`
7. **Parameter evolution** — `update_sim_vals()` prints a new `PARAMS` set for sim1..sim5: the best and second-best sims are kept and the others are random mutations of them. It is a hand-run genetic search: the printed dict is pasted back into `PARAMS`, and sim performance is fed back through the `*_VALUE` / `BEST_SIM` inputs.

### Offline parameter search
`python3 param_searching.py [--n 20] [--years 2] [--windows 6] [--holdout 2] [--seed S]` (or `./run_sim.sh [N] [YEARS]`) backtests the current sims plus `--n` candidates made with `entrypoint.mutate()`, in parallel, on several windows. The last 25 years are cut into back-to-back, non-overlapping `--years` windows; `--windows` of them are drawn at random to rank candidates (median rank by Sortino, ties by mean Sortino) and `--holdout` others to check mutants: a mutant is promoted only if it beats its parent's Sortino in a majority of held-out windows (current sims are always eligible). `--seed` fixes both the mutants and the windows. It prints the best eligible candidates as `PARAMS` entries, renumbered `sim1..` by rank (not by their current sim number). A `spy` row (buy SPY on each window's first day and hold) is included as a benchmark, and an `ew_survivors` row (equal amounts of every stock the backtest could trade that day, priced ≥ `MIN_PRICE`, bought and held): all of them survived to today, so a sim must beat it to show an edge beyond survivorship bias. Prices and features are computed once (`backtesting.load_history`) and sliced per window (`History.window`). `backtesting.py` replays each day: it rebuilds the universe (top 100 by Sortino as of that day, plus `stock_watcher`, plus held stocks), the metrics and the next-day ranges using only data up to that day, then runs the unchanged `TransactionDeterminer` (it records orders in `.orders`). It places each order's `q` shares as a day limit order against the next day's prices. Each candidate is scored as sim1, with its own `macd` driving both its direction column and the next-day trend labels. The symbol list is today's, so results carry survivorship bias. About 2 minutes per candidate per 3-year window; the defaults (25 candidates, 8 two-year windows) take roughly half an hour on 10 cores.

### Live/backtest parity check
`python3 parity_check.py [SYMBOL ...]` computes the live metrics and next-day distributions and what `Backtest` builds for the latest trading day, for a few symbols and every distinct `macd`, and exits non-zero if any column differs by more than its tolerance. Run it after changing either side's metric code. Percentiles differ by up to ~0.025 by design (live ranks over 10 calendar years less warm-up, the backtest over 2520 trading days).

Account keys (`et`, `fid`, `schwab`, `dm`, `sim1`..`sim5`) are the join keys across holdings columns, `PARAMS`, `P_STATS0_BUY`, and the derived `<account>_status`, `_norm`, `_target`, `_diff`, `_bid_ask`, `_nshares` columns. `PARAMS['dm']` aliases `PARAMS['et']`. Adding an account means touching all of these, plus the hardcoded lists in `get_transactions` and `join_metrics_and_transactions`.

## Related code elsewhere in the repo
- `rstuff.sh` opens companion R scripts in `../R/` (`expectation40Year.R`, `algos.R`) used alongside the daily run.
- `../daily_old/` sits next to this directory (an earlier version of this pipeline).
