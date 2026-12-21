# Methodology to-do

From the methodology review of 2026-12-20. Ordered by suggested priority.

## 3. Bugs that change which stocks are traded
- [x] 3a. NaN RSI silently drops stocks. Root cause is data, not the RSI code: Yahoo returns one row for EA, ROKU (and likely the others: AES, BLFS, KVUE, PSKY, TECH, WBD), so RSI can't be computed. Filling with the median would be wrong; now a warning names any stock without a status. None are currently held.
- [x] 3a'. Decided: warning only (held stocks without a status are still never sold). Warning now prints bold white on red (`mod_utils.alert`) so it stands out from the plain-red progress messages.
- [x] 3b. `list.remove()` return value (`None`) assigned to `current_stocks['lingerers']` in `stock_holdings_updating.py`; list also mutated while iterating.
- [x] 3c. Trade budget (`exact_amt`) counts full `nshares` while orders are for the scaled-down `q`.
- [x] 3c'. Bug: sign is now kept relative to the trade's direction. Buys scale with positive status, sells with negative status; status against the trade gives q = 0. Sims' PARAMS were evolved under the old rule, so re-score them with `param_searching.py` before relying on them.

## 2. Signal and sizing logic
- [x] 2a. Next-day trend labels now use sim1's MACD (live, with 4 years of EMA warm-up) and each candidate's own MACD (backtest). For A the old labels already agreed on 98.8% of days, so expect a small effect.
- [x] 2a'. Trend columns are now named by their MACD (`<SYM>_trend_<fast>_<slow>_<signal>`); `entrypoint` rebuilds `next_day_distributions.csv` (and `stock_metrics.csv`) whenever a column the current PARAMS need is missing, whatever `MAIN_START` says.
- [x] 2a''. Direction columns are now named by MACD (`direction_<fast>_<slow>_<signal>`), so a changed `macd` forces a metrics rebuild too.
- [x] 2b. Each account now uses its own `<account>_direction` and the next-day trend column for its own `macd` (metrics compute a direction for every account, not just the sims).
- [x] 2c. Sizing now uses only the shape of the status (scaled status minus the scaling's constant), so `sortino_scaled_exp` alone sets its level; the intercept/offset still sets buy/sell sizes and limits. Current PARAMS converted (exp + constant): sizing verified identical. Mutation floor for the exp lowered from 1 to -4.
- [x] 2d. Closed without a fix (decided): under the current rule the lowest-Sortino stocks get almost no weight anyway (sim1: 0% in the bottom quartile), so status not moving them has little practical effect. Lowest-Sortino stocks get base 1, so status has no effect on them; scale shifts with the universe. Tried weight = sortino_scaled ** exp × e ** shape and reverted: with the quadratic accounts' converted exp now negative (≈ −0.5 to −0.9), it removed their high-Sortino preference (et/sim1: 0% → 60% of weight in the bottom Sortino quartile; 67–73% of weight moved). Needs a different form or a re-search before live use.
- [x] 2e. Sortino shrunk toward the median by `sortino_years / longest` (new `sortino_years` metrics column; also in the backtest). Short histories leave the cap; the lower 98% cap now clips some 10-year stocks (scaled values move up to 0.34).
- [x] 2i. Stocks with under 1 year of history (`MIN_STATUS_YEARS`) get no target, like stocks under $2 (ANT: 5.5% of sim1 -> 0). Held ones get a target of 0. No current holding is affected (SNDK, Q, GEV are all over 1 year).
- [x] 2f. Lingerer `DECAY` deleted (decided); lingerers are sized like any other stock. `compile_data` still sets all `in*` fields to 1.
- [x] 2g. Neutral-status probability is clamped into `[MIN_P, MAX_P]`, so the limit quantile now rises with status for buys and sells alike.
- [x] 2h. Next-day moves are now in units of the volatility at the time (EWMA span-20 true range), and limits rescale by today's volatility. On 58 stocks, 10 years, a 10% buy limit filled 6% / 9% / 17% of days in calm / normal / turbulent periods before, 11% / 10% / 9% after.

## 1. Parameter search
- [x] 1a. `param_searching.py` now scores every candidate on 6 selection + 2 held-out non-overlapping 2-year windows (defaults; `--windows`, `--holdout`, `--years`), ranks by median rank over the selection windows, and promotes a mutant only if it beats its parent in a majority of held-out windows. (Before: one random window, and seeds 1 and 2 landed 5 months apart.)
- [ ] 1b. Live `BEST_SIM` picked from weeks of correlated, noisy sim returns; use a paired test or longer period.
- [x] 1c. Partial fix (decided; point-in-time constituents too onerous): `param_searching.py` adds an `ew_survivors` benchmark, an equal-weight buy-and-hold of every tradable stock on each window's first day. Sims must beat it, not just SPY, to show an edge beyond survivorship.

## 4. Data and timing
- [x] 4a. `utils/price_cache.py` serves only finished bars: a history saved before 16:15 ET on a weekday is served without that day's bar, and re-downloaded after 16:15.
- [x] 4c. `parity_check.py` compares live and backtest metrics/next-day rows on the latest day (all pass; catches a planted geomean-window change). Known small drift: percentiles up to ~0.025 from different ranking windows.
