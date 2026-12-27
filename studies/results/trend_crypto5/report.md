# Study trend_crypto5

Claim: Holding a coin when its trailing L-day return is above zero and staying in cash otherwise, over the five most traded crypto coins as known at each month start, earns a higher net Sharpe ratio than holding the same coins equally and resetting to equal weights on the same schedule.

Window 2024-02-01 to 2026-04-30 (820 days); 72 trials; dataset version `c5a914697292baca0b2cee076e11ec8e58927b91`; code version `e506c3a881c95324d1f5f059fdf86dc2f72b38e1`.
Testing rows: none. The whole window lies in the Holdout partition (observed, not sealed).

## Decision (primary trial only)

Status: inconclusive-underpowered

Reason: paired net Sharpe difference 0.179, 90% interval [-0.607, 0.830]; plateau verdict peak (floor)

## Primary trial, whole window

| arm | days | net return (whole window) | volatility (annual) | Sharpe (annual) | HAC Sharpe (annual) | max drawdown (whole window) | turnover (a year) |
|---|---|---|---|---|---|---|---|
| strategy | 820 | 0.180 | 0.410 | 0.383 | 0.370 | -0.356 | 28.353 |
| benchmark | 820 | -0.220 | 0.718 | 0.204 | 0.215 | -0.627 | 9.331 |

Net return and max drawdown are for the whole window; volatility, Sharpe and turnover are annual. HAC Sharpe is the Sharpe ratio adjusted for day-to-day correlation in the returns (HAC: heteroskedasticity and autocorrelation consistent).

Paired Sharpe difference: 0.179, interval [-0.607, 0.830]. Separate test, of the average daily return and not of the Sharpe ratio: sign-flip p 0.971 for the mean daily return of the strategy minus that of the benchmark.

## Beside the decision (not in the rule)

- Deflated Sharpe at K = 72: -1.217 (p 0.966). The deflated Sharpe is a test of the primary trial's Sharpe ratio that allows for the 72 variants tried (the best of many tries looks good by luck) and for skew and fat tails in the returns.
- Years needed to detect an annual Sharpe of 0.3: 50.09 (163.24 with Bonferroni over 72 trials); the window has 2.25 years. The expected effect is treated as the Sharpe of the paired difference.
- Plateau over 20, 30, 40, 50, 60, 70, 80, 90, 100: peak (floor).

## Data and kill-criterion facts

- Eligible markets at each month start: 2024-02-01 = 5; 2024-03-01 = 5; 2024-04-01 = 5; 2024-05-01 = 5; 2024-06-01 = 5; 2024-07-01 = 5; 2024-08-01 = 5; 2024-09-01 = 5; 2024-10-01 = 5; 2024-11-01 = 5; 2024-12-01 = 5; 2025-01-01 = 5; 2025-02-01 = 5; 2025-03-01 = 5; 2025-04-01 = 5; 2025-05-01 = 5; 2025-06-01 = 5; 2025-07-01 = 5; 2025-08-01 = 5; 2025-09-01 = 5; 2025-10-01 = 5; 2025-11-01 = 5; 2025-12-01 = 5; 2026-01-01 = 5; 2026-02-01 = 5; 2026-03-01 = 5; 2026-04-01 = 5.
- Month starts with fewer than 3 eligible: 0.
- Days with no funding row: 609; partial funding days: 15; gaps in bars: 0 (all counted over the study window only, summed over the markets ever eligible).
- Of those days with no funding row, none fell while a market was held: the run stops with an error when a held market has no funding row, so this report exists only if there were none.
- Forced exits (market stopped trading while held), summed over the 72 trials: 0 (primary trial: 0). Weights not filled because the market had stopped trading, summed over the 72 trials: 0 (primary trial: 0). Trades skipped under the venue minimum, summed over the 72 trials: 15050 (primary trial: 402).

Assumptions (not estimates):
- expected_effect = 0.3 (annual Sharpe difference): chosen before any data was read; it only sets how many years would be needed to see an effect of that size; it is not estimated from this data
- half_spread_bps crypto = 2: a round figure for each side, not measured, because order-book data exists only after the data cut; the 2x cost level doubles it; not tuned to returns
- block_length = 20 days: about a month, longer than the usual rule of thumb (n to the power one third, about 9 for this window) because positions persist for weeks; not tuned
- capital_usd = 10000: used only to decide which trades fall under the venue's 10 US dollar minimum order; not a statement about the size to trade
- fee: the taker rate of fee tier 0 from data/hl_cob/fee_schedule_base_tier.csv, because every fill is a market order at a close
- primary trial = look-back 60, daily rebalance, 1x cost, 1-day delay: round figures near the middle of the grid, fixed before any return was computed
