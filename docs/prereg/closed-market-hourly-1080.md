# Pre-registration: closed-market stock perps, hourly test (#1080 step 1) and 5-minute signals (#1090)

Written 2026-12-09, **before any premium or return statistic was computed on real
Hyperliquid data**. What was looked at on real data: row counts, date ranges, the
number of distinct hours and runs of hours, and the market list (all counts and
labels, never a premium, price or return). The counts script is
`scripts/closed_market_sample_counts.R`; it replaces every premium and price with a
constant before it builds anything (`cm_sample_counts()`, tested to be unable to
depend on a value).

The sealed copy of the two hypotheses is written by
`scripts/seed_closed_market_trial.R` (status `proposed`, sealed at inception, per
`.claude/rules/research-log-honesty.md`). **That script has not been run against the
tracked research log.** Running it, and the real-data run below, are separate
owner-visible steps (L2).

Source of the idea: [Aperiodic, 2026-11-19](https://blog.aperiodic.io/p/closed-market-stock-perps),
read for ideas only. Every figure from it below is the author's unverified claim.

## 1. Hypothesis (#1080 step 1)

On US-listed xyz stock and index perps, the hourly funding `premium` (perp over
oracle) predicts the next hour's perp return, net of funding, **more negatively**
when the NYSE regular session is shut than when it is open. A high premium is
followed by a fall, and more so while the cash market is closed.

This is **not** a test of the post's 15-minute claim. The post says a 5-minute delay
removes most of its profit, so neither a pass nor a null at one hour says much about
it. Trade-price reversal is not used (bid-ask bounce is larger in thin closed hours
and would show up with no edge).

Null: the interaction coefficient is zero or positive.

## 2. Model

For market *i*, return bar opening at hour *B*:

`y[i,B] = a[i] + b1 * z[i,T] + b2 * z[i,T] * closed[B] + b3 * closed[B] + e`

- `y` = `log(close/open)` of the bar minus the funding the long pays over that bar
  (the funding row stamped at the bar's close; a positive rate means the long pays).
- `z` = the premium of the funding row stamped *T*, minus the mean of the premium over
  the prior 24 hourly slots (at least 12 present). Scale does not affect the t-statistic.
- `closed[B]` = TRUE when the NYSE session of the bar's open is not `regular`
  (`nyse_session()`: extended, overnight, and weekend or holiday all count as closed).
- `a[i]` = a separate intercept per market (within-market demeaning).
- Standard errors clustered by return-bar hour (the markets move together, so the
  independent unit is the hour); CR1 small-sample factor `G/(G-1)`.
- The statistic is `b2`. Predicted sign: **negative**.
- Code: `cm_build_panel()`, `cm_interaction()` in `R/hl_closed_market.R`.

Reported, not binding: the same fit with `closed` replaced by the weekend/holiday
class alone, and by session (extended / overnight / weekend), to say where an effect
sits if one is found.

## 3. Population

US-listed single-stock, ETF and US-index `xyz:` markets from
[`data/hl_xyz_us_markets.csv`](../../data/hl_xyz_us_markets.csv), one row per xyz market,
with a `source` column.

- The class is derived by `hl_us_listing_class()` from the committed `perp_markets`
  table: the listing venue at the end of `long_name` (`Nasdaq`, `NYSE`, `NYSE Arca`,
  `Cboe BZX`), `category`, and for indices the words "U.S." in `definition`.
- 150 xyz markets: 88 in scope (86 US-listed stock or ETF, 2 US index), 25 out of scope
  (non-US listed, non-US index, commodity or FX), 37 unclassified.
- The 37 unclassified rows carry `# MANUAL: no source`: `perp_markets` has neither a
  `long_name` nor a `category` for them. They stay **out** of the population until a machine-readable source
  classifies them. This is a gap in the list, not a decision about those markets.
- PR #1165 (not merged when this was written) adds an `underlying` column; the list
  should later be derived from it and the venue rule retired.

Bars: one-hour perp bars with at least **20 trades** in the return bar, `traded` true,
from 2026-04-21 (first hourly bar) to the latest fetched (2026-11-29). Dropped: any
return bar or signal hour that spans 09:30 New York **on a trading day** (a weekend
or holiday has no open, so nothing is dropped there). The hour that spans 09:30 moves
with daylight saving, so it is computed with `nyse_straddles_open()`, never hard-coded.

Known gap: an early-close day (13:00 close, for example the day after Thanksgiving) is
not modelled by the calendar package; 13:00 to 16:00 on those days is labelled
`regular` although cash is shut. At most a few days a year; it moves a handful of bars
from closed to open and does not change any rule below.

## 4. Timing conventions

### Which hour a funding row describes

- Hyperliquid docs (funding page): "The funding rate on Hyperliquid is paid every hour."
  and "The premium is sampled every 5 seconds and averaged over the hour."
- The docs do **not** say whether the hour is the one that ends or the one that starts at the
  stamp.
- Committed fixture `tests/testthat/fixtures/hyperliquid/funding_sol.json`: every row is
  stamped within 5 minutes after the hour (for example `time` 1761955200078, 78 ms after
  the hour). The stamp is a boundary, and it is tested to be one
  (`test-hl-closed-market.R`). The fixture cannot say which side of the boundary the
  average covers.
- **Pre-registered convention:** a row stamped *T* describes the hour **ending** at *T*
  (average taken over the hour, paid at *T*), so it is known at *T*. The primary test
  predicts the bar that opens at *T*.
- **Guard against being wrong:** if the row actually covers the hour starting at *T*, the
  bar opening at *T* is contaminated. The skip-one-bar variant (return bar opens at
  *T + 1 h*) is part of the pass rule, and a planted same-hour leak is shown in the tests to
  look like a result at skip 0 and to vanish at skip 1.
- **Required before the verdict (L2, part of the real-data step):** from 2026-11-22 the
  5-minute `perp_ctx_5m` data holds `premium` every 5 minutes. For the hours covered,
  compare the funding row stamped *T* with the mean 5-minute premium over `[T-1h, T)`
  and over `[T, T+1h)`. The window with the smaller mean absolute difference is the
  convention. If it is not the pre-registered one, the primary test becomes skip 1 and
  the skip variant becomes skip 2. This compares premium with premium and uses no return.

### Funding in the return

A positive rate means the long pays the short (docs: "If the contract's price is higher
than the oracle price, the premium and hence the funding rate will be positive, and the
long position will pay the short position."). The long's net return over a bar is the
price return minus the funding stamped at the bar's close.

`fundingRate` is **not** the signal. Per the #1080 follow-up, the settled rate is
clamped, so most movement in the premium never reaches it; the separate `premium` field
is the signal.

## 5. Oracle behaviour in closed hours

What the committed material and the public docs say:

- trade.xyz specification index (committed fixture `trade_xyz_specification_index.md`),
  for a US single stock (TSLA): "External Session Hours: 24/5, from Sunday 8:05 PM ET to
  Friday 8:00 PM ET"; "Internal Session Hours: Friday 8:00 PM to Sunday 8:05 PM ET, and
  follows equities holidays & trading hours".
- trade.xyz equity-indices page (read 2026-12-09), for SP500 and XYZ100: "During the
  cash session, the spot index value is used directly as the oracle price. Outside the
  cash session, the futures price is discounted to an implied spot value using an
  empirically observed discount rate."
- The trade.xyz external-price page was fetched on the same date; its text held only a
  title line, so it gives no description for single stocks and ETFs outside the cash
  session.

Reading: on weeknights (20:00 to 04:00 ET, Monday to Thursday) a stock perp has an
**external** session, so its oracle follows some outside price. At weekends and
holidays the market is in its **internal** session, and the method by which the oracle
moves then is **not documented in anything we hold**. Whether the oracle is frozen,
follows futures, or follows the perp itself changes what `premium` means in those
hours, and so whether the interaction means anything.

**Pre-registered outcome: INDETERMINATE until determined.** `cm_verdict()` takes
`oracle_known`, and it is FALSE until a dated line is added to section 10 citing a
source that states the oracle method for single stocks and ETFs in the internal
session. The real-data run may be performed first, but while `oracle_known` is FALSE its
verdict can only be INDETERMINATE.

## 6. Constants (one home: `cm_prereg()` in `R/hl_closed_market.R`)

| Constant | Value | Why |
|---|---|---|
| Headline bar | `t <= -3` on the interaction | Issue #1080 |
| Side bar (each half, liquid third, skip-one-bar) | same sign and `t <= -2` | A half or a third has less power; the headline carries the 3. Chosen here |
| Minimum trades in the return bar | 20 | The post's closed-hours bars are thin (about 50 at weekends in our data); 20 leaves 199,829 closed bars (10 leaves 222,884; 50 leaves 163,255; those two are reported only) |
| Minimum usable closed bars | 2,000 | Below this even a pass is not trusted |
| Minimum distinct closed hours | 200 | Cluster-robust SEs need many clusters; 200 is far above the usual 50 |
| Power | 80% | Convention |
| Target effect | 0.02 | Closed-minus-open rank IC the post implies: about 4% (closed) minus under 2% (regular). The post's claim, unverified; used only to size |
| Halves | split at the median closed hour | Fixed by the sample, not by results |
| Most liquid third | top third of markets by median trades per bar over all their bars | A market property, not an outcome |

## 7. Power (counts only)

Counts at the pre-registered settings (skip 0, 20 trades), from
`scripts/closed_market_sample_counts.R` on data fetched through 2026-11-29:

| Quantity | Count |
|---|---|
| Markets with funding and bars | 88 (86 US stock or ETF, 2 US index) |
| Funding rows in scope (2025-10-13 to 2026-11-29) | 438,119, none with a missing premium |
| Hourly bars in scope (2026-04-21 to 2026-11-29) | 353,239, of which 15,523 untraded |
| Usable bars | 243,786 |
| Usable closed bars | 199,829 |
| Distinct closed hours | 4,240 (2,120 per time half) |
| Distinct open hours | 765 |
| Runs of consecutive closed hours | 154: 33 weekends or holidays, 121 weeknights |
| Usable closed bars per market | smallest 56, median about 2,108 |

With a standardised predictor and outcome the standard error of a slope is about
`1 / sqrt(n_eff)`, so reaching `|t| >= 3` with 80% power needs a true standardised effect
of at least `(3 + 0.842) / sqrt(n_eff)`. The interaction compares closed with open
hours, so its information is `n_closed * n_open / (n_closed + n_open)`.

- `n_eff` = 4,240 × 765 / (4,240 + 765) = **648** independent hours.
- **Smallest detectable effect: 0.151** (standardised slope difference). Counting every
  bar as independent would give 0.009; that ignores that the markets move together and
  is rejected.
- To detect the target effect 0.02 would need `n_eff` of about **36,900**, about 57 times
  what we have.
- The weekend or holiday sample is 33 runs; effects confined to them are weaker still.

So the hourly test can confirm only an effect about 7.5 times the post's own
closed-minus-open difference. **A miss on this sample is INDETERMINATE (underpowered),
not FAIL**, and more data of the same kind would help (research-log status
`inconclusive-underpowered`).

## 8. Outcomes (`cm_verdict()`)

Checked in this order:

1. **INDETERMINATE** if the oracle's closed-hours behaviour is unknown (section 5).
2. **INDETERMINATE** if usable closed bars < 2,000 or distinct closed hours < 200.
3. **INDETERMINATE** if any estimate cannot be computed.
4. **PASS** if all hold: interaction negative with `t <= -3`; and negative with `t <= -2`
   in the first half, in the second half, in the most liquid third, and in the
   skip-one-bar variant.
5. Otherwise **INDETERMINATE (underpowered)** if the smallest detectable effect is above
   the target effect 0.02.
6. Otherwise **FAIL** (adequately powered, a condition not met). A fail is reported, not
   tuned away.

With the counts in section 7, rule 5 applies to any miss today.

Research-log mapping: PASS -> `supported`; FAIL -> `refuted`; INDETERMINATE for an unknown
oracle -> `inconclusive-unmeasurable`; INDETERMINATE for low power or thin sample ->
`inconclusive-underpowered`.

Resulting-prohibition: the rules above were fixed from the post's description and the
counts, not from any recent premium or return. No parameter is tuned after the run;
a change is a recorded deviation (section 10).

## 9. Pre-registration for #1090: 5-minute signals

Nothing is computed here. The 5-minute data (`perp_ctx_5m`) holds 18 daily partitions
from 2026-11-22 to 2026-12-09, which is two complete weekends (28 to 29 November and
5 to 6 December), one holiday (26 November) and one partial Sunday. It is lossy:
the collector loses slots when the laptop sleeps (#1080 follow-up), so slot coverage is
itself a gate.

**Signals** (each at the close of 5-minute slot *t*; the post's book-imbalance signal is
**not testable**, because we do not store the book):

- S1: `mid / oracle - 1` less its trailing 1-day mean (288 slots). Expected sign: negative
  (a high premium is followed by a fall).
- S2: own 15-minute mid return (3 slots). Expected sign: negative (reversal; the post's
  trades are "mostly long after sharp drops").
- S3: `xyz:XYZ100` 15-minute mid return (3 slots), for the other markets. Expected sign:
  positive (an index lead).

**Target:** mid return over the 15 minutes starting one slot after the signal, so a
latency of one bar is built in.

**Rank IC:** per slot, the Spearman correlation across markets of the signal with the
target, multiplied by the expected sign, then averaged over slots. Computed separately
for `regular` slots and for non-`regular` slots (`nyse_session()`).

**Shuffle test:** permute the signal across markets within each slot, 2,000 times. The
closed IC is "real" if it exceeds the 99.67th percentile of the shuffled closed ICs
(0.01 / 3 signals).

**Trade rule for the net test:** enter at the open of slot *t+1* in the signal's direction
when the signal is in the top decile of its own trailing 7-day absolute distribution,
hold 15 minutes, one position per market at a time. Cost per trade: twice the base-tier
taker rate from `data/hl_cob/fee_schedule_base_tier.csv` scaled by `hl_fee_multiplier()`
(`R/hl_cob_inputs.R`), plus half the impact-price spread from the context rows (a rough
book proxy), plus the funding paid over the hold (15/60 of the hourly rate).

**PASS** (all):

- closed IC >= 0.03 for at least one signal and beyond its shuffle threshold;
- closed IC minus regular IC >= 0.02;
- mean net return per trade > 0 with a 95% bootstrap interval, resampled by closed block
  (weeknight or weekend or holiday), whose lower bound is above 0;
- the closed IC has the expected sign in both halves of the closed blocks.

**INDETERMINATE** (checked first):

- fewer than 8 weeks of data (not before 2027-01-17) or fewer than 8 complete weekend blocks;
- slot coverage below 90% in the closed blocks;
- the oracle's closed-hours behaviour unknown (section 5);
- a miss while underpowered: independent 15-minute closed windows (non-overlapping) fewer
  than `(3 + 0.842) / 0.03` squared, about **16,400**, about 49,000 closed 5-minute slots
  or roughly seven months at full slot coverage.

**FAIL:** otherwise.

These thresholds are chosen here, before any 5-minute statistic exists, from the post's
stated IC (4 to 6% closed, under 2% regular) and our own cost files. No model is fitted
(the post's walk-forward LightGBM is out of scope), so no model-selection freedom exists.
There is no code for #1090 yet; the verdict function for it is a later PR.

## 10. Determinations and deviations (append-only)

| Date | What | Source |
|---|---|---|
| 2026-12-09 | Pre-registration written; `oracle_known` = FALSE | this document |

Changing any constant in section 6, any rule in section 8 or section 9, or the funding
convention after the real-data run starts is a deviation and gets a row here.

## 11. What this PR does not do

- It does not run the test on real data, and adds no target to `docs/_targets.R`.
- It does not write to the tracked research log; the seed script is only tested on a
  temporary copy.
- It does not resolve the 37 unclassified markets or the oracle question.
