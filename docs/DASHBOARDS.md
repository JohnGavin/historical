# Dashboard Inventory & Objectives

> Living inventory of every dashboard in `docs/`. This is the artifact the
> **`dashboard-output-first` rule** (issue #514) reviews against in Phase 0
> step 2 (locate the home), step 4 (template recipe), and step 5 (consolidation
> review). Keep it current: every feature that adds/changes a dashboard output
> updates the relevant row here, and every feature proposes at least one
> consolidation against this list.

**Current count: 14 standalone dashboards** (11 after the #514 consolidation, plus `failures.qmd`, which replaces three separate failure lists and so adds one page while removing three sections; plus `hyperliquid.qmd`, which this inventory had left out, and `hyperliquid-data.qmd` (#1099); see the consolidation decisions at the end). The causal-DAG is an embedded surface inside
`falsification.qmd`, not a standalone dashboard.

## Site structure (pipeline order)

The site explains the pipeline as its structure: **Data → Strategies → Costs → Testing → Verdict → Failures**, with exploratory pages in an Appendix. Every page carries the same navigation bar, built at runtime by `docs/vignette-shared.js` from one array (`HD_SITE_NAV`, the only home of the page list; a new page is a one-line edit there). The bar is not a Quarto website navbar, because the site mixes `format: dashboard` and `format: html` pages and `scripts/build.sh` renders them one at a time.

| Nav group | Pages | Pipeline stage it answers |
|---|---|---|
| Overview | `index` (pipeline diagram + verdict table) | The whole pipeline in one screen |
| Data | `index#datasets`, `hyperliquid-data` | What data the strategies run on (table derived from `hd_datasets()`); whether the published Hyperliquid stablecoin data is sound |
| Strategies | `stock-backtest`, `macro-defense-rotation`, `momentum-prepeak` | Each idea, backtested |
| Testing | `falsification`, `evidence` | Is it alpha, or luck and factor exposure? |
| Verdict | `leaderboard` | Net-of-cost ranking and each strategy's Keep / Watch / Failed |
| Failures | `failures` | Why each Failed or Watch strategy is not Keep |
| Appendix | `avoid-worst-days`, `bdbb-sol`, `quiz`, `api-historicaldata` | Exploratory, not part of the verdict |

Costs has no page of its own: net-of-cost columns are on the leaderboard, so the Costs box on the front page links there.

Shared CSS and JS live in `docs/vignette-shared.css` and `docs/vignette-shared.js`. Page headers keep only page-specific rules; the black navbar strip is opt-in via `<html data-hd-navbar="black">`. The color-scheme meta is injected once by `docs/_quarto.yml` for both `html` and `dashboard`, not per page.

## Inventory

| Dashboard | Objective | Primary visible outputs | Data source |
|---|---|---|---|
| `index.qmd` | Front page: pipeline diagram, verdict table, dataset catalogue | Six linked pipeline stages; verdict table (Strategy / Verdict / Why, Keep then Watch then Failed, counts and rule computed); headline stat block (tickers/rows/datasets/years/functions); dataset table derived from the registry; card grid in pipeline order | `strategy_verdict`, `hd_datasets()`, `hd_tickers()`, `hd_factors()` |
| `leaderboard.qmd` | Rank all strategies by risk-adjusted return; central output | Ranking table: default-visible columns are Strategy/**Verdict** (Keep / Watch / Failed, reason on hover)/Sharpe/**Detection**/Net CAGR/MaxDD/**Rigour**; CAGR/CVaR95/Vol/**Gross (now)**/**Gross (target)**/SSR/Top5%/Credible and the rest sit behind the Columns (colvis) button; with detection-power and rigour-coverage verdicts and vol-normalised leverage-allocator target inline (#726/#728, #626, badges + always-visible summary callout); partition table; equity-curve plotly (range slider); monthly-returns heatmap; bootstrap-CI table; alpha-decay; regime-adjusted Sharpe; Kelly table; structural-breaks dot plot; correlation matrix | `tar_read(leaderboard)`, `strategy_verdict` (Verdict column and caption counts), `strat_deflated_sharpe` (Rigour tooltip only), `leverage_allocator_gross` (Gross (target) badge only), `boot_ci_summary`, `structural_breaks_summary`, `strategy_correlation` |
| `falsification.qmd` | Test causal integrity / robustness gauntlet (its Failed Strategies section now points to `failures.qmd`) | Scorecard (Verdict/HAC t/Sharpe/Alpha/R²); null-rejection heatmap (6 envs × strats); FF5+Mom alpha scatter; HAC t comparison; multiplicity K_eff table; WFC 2×2; **covariance regularisation table + conditioning/OOS dot plots (#498)**; causal DAG (Mermaid/D3, tabbed); implication tests; risk-architecture table; **Liquidity tab: ADV-cap on/off impact table (#625, discharges the standing `backtest-robustness.md` reporting requirement); dashboard-universe liquidity summary + volume stats, computed against `stk_universe` rather than the ingestion-side `consolidated_equity` (#625 Option A, wired but not yet `tar_make()`-verified)** | `fals_vig_*`, `wfc_all_summary`, `cov_diag_vig_table`, `cg_dag`, `cg_test_implications`, `fals_summary`, `fals_vig_names`, `stk_max_adv_cap_impact`, `equity_daily_liquidity_summary_tbl`, `equity_daily_volume_stats` |
| `evidence.qmd` | Long-run pervasiveness evidence: does the equity premium pass the test in each country | Key finding tab (one country table with the pass or fail verdict and the crisis years, and Germany with and without 1922); Equity Premium Heatmap tab; Non-US Share Index tab (yearly dollar index of shares outside the US from 1871, equal- and GDP-weighted, with the comparison with EFA); Notes tab | `jst_equity_premium`, `jst_country_table`, `jst_germany_hyperinflation`, `jst_crises`, `jst_summary`, `jst_exus_index`, `jst_exus_check`, `jst_exus_summary` |
| `failures.qmd` | One record of every Failed and Watch strategy, and of retired experiments | Table of strategies whose computed verdict is not Keep: failing test(s), key metrics, written reason, decided-on date, issue link, revisit-if; dynamic caption with the verdict counts and rule. Tab "Retired experiments": the corrected European CISS overlay result by publication delay, derived from targets | `strategy_verdict` (from `leaderboard`, `fals_summary`, `data/strategy_register.csv`); `eur_params`, `eur_ciss_sensitivity`, `eur_results` |
| ~~`factor-max.qmd`~~ | ~~MAX signal at factor level~~ | ~~Cumulative-return plotly (log); metrics table (IS/OOS/Full); factor-selection bar chart; MAX-signal heatmap; ETF comparison~~ | ~~`fm_cumret_plot`, `fm_metrics`, `fm_selection_freq`, `fm_heatmap`~~ **→ merged into `stock-backtest.qmd#factor-level-deep-dive` (#514 merge 2/3)** |
| ~~`drif.qmd`~~ | ~~DRIF elastic-net signal at factor level~~ | ~~Cumulative-return plotly; metrics table (seal warning on Validation); selection-frequency table; DRIF-vs-MAX comparison; parameters table~~ | ~~`drif_cumret_plot`, `drif_metrics`, `drif_params`, `drif_selection_freq`, `drif_vs_max_plot`~~ **→ merged into `stock-backtest.qmd#factor-level-deep-dive` (#514 merge 2/3)** |
| `stock-backtest.qmd` | Cross-sectional: MAX/DRIF on 660 stocks vs 5 factors | 2×2 strategy matrix; equity curves (4 strats, range slider); metrics table; key-findings matrix; per-signal detail (plots, pros/cons, factor exposure); XGBoost DRIF section | `stk_max_metrics`, `stk_drif_metrics`, `fm_metrics`, `drif_metrics`, `stk_all_comparison_plot` |
| `avoid-worst-days.qmd` | Thought experiment: return asymmetry | Conceptual $100→$165 vs $75 chart; temporal-clustering analysis; discussion (not tradeable) | Inline SPY daily returns |
| ~~`european-overlay.qmd`~~ | ~~VIX-style signals on European equities vs ECB CISS~~ | ~~CISS-vs-VIX correlation table; CISS sub-market breakdown; CISS time series plotly; regime-allocation table; performance comparison~~ | ~~`ecb_raw`, `aw_vix_daily`, `hd_ecb()`~~ **→ retired; redirect stub points to `failures.qmd` (tab "Retired experiments"). Its published CISS result traded on the same day's reading with whole-sample cut-offs and was wrong (#771, #564)** |
| ~~`jst-dashboard.qmd`~~ | ~~Interactive 155-yr equity premium, 18 countries~~ | ~~Pervasiveness table; decade×country heatmap; crisis timeline; crisis-frequency table; summary callouts~~ | ~~`jst_equity_premium`, `jst_pervasiveness`, `jst_crises`~~ **→ merged into `evidence.qmd#historical-evidence` (#514 merge 1/3)** |
| `macro-defense-rotation.qmd` | Macro hedge rotation (TLT/GLD/DBC/UUP vs SPY) | Normalised price chart; performance-metrics table (by partition); regime overlay; win-rate table; allocation table | `bt_prices`, inline backtest |
| `momentum-prepeak.qmd` | Büsing (2022) pre-peak vs post-peak 12-2 momentum | Equity-curve comparison (pre/post/combined); summary metrics; bankruptcy-events table; signal-decomposition explanation | `mom_prepeak_*`, `mom_postpeak_returns`, `mom_combined_returns`, `strategy_names` |
| `bdbb-sol.qmd` | M/G/∞ queueing model (Varma 2026) on SOL/USD | Data-coverage table; rolling-diagnostics table; regime-distribution bar chart; tail-risk predictivity table | `bdbb_sol_dv`, `bdbb_sol_fit`, `bdbb_sol_metrics` |
| ~~`negative-results.qmd`~~ | ~~Archive of failed strategies (detailed)~~ | ~~Failed-strategies scorecard; detailed failure cards; lessons-learned callouts; portfolio implications~~ | ~~`fals_summary` filtered Alpha t < 2.0~~ **→ merged into `falsification.qmd#failed-strategies` (#514 merge 3/3)** |
| `quiz.qmd` | Educational: real vs synthetic equity curves | Quiz interface (side-by-side plotly); difficulty badges; results card; explanation panels | `quiz_json`, quiz-logic.js |
| `hyperliquid.qmd` | What holding beta costs on Hyperliquid perpetual markets (listed here by #1099; it was missing from the inventory) | Cost-of-beta tables built from the Hyperliquid tables | targets store (`docs/_targets`), built by `scripts/build.sh` |
| `hyperliquid-data.qmd` | Is the published Hyperliquid stablecoin data sound (#1099): the first tab, Stablecoins; later asset classes become sibling tabs | Pair selector; tabs Quality (check results, worst first), Peg (distance from the peg in bps, range slider, y clipped with outliers marked), Depeg days (drilldown day, 15-minute bar, trades), Volume (estimate), Liquidity proxy, Schema; relationship diagram | JSON files on Hugging Face (`hyperliquid/dashboard/stablecoins/`) written by `R/hl_dashboard/_targets.R`, run by `.github/workflows/hl-dashboard.yml`; read by the page at load, not by `docs/_targets` |

## Overlap Clusters

1. **Strategy performance** — `index` → `leaderboard` → `falsification`: ranking, equity curves, and verdicts that reference each other.
2. ~~**Per-strategy deep dives** — `factor-max`, `drif`, `stock-backtest`, `macro-defense-rotation`, `momentum-prepeak`: all show definition + cumulative-return plotly + metrics table + signal analysis. `stock-backtest` already subsumes `factor-max`/`drif` as a 2×2.~~ Resolved: `factor-max` and `drif` merged into `stock-backtest.qmd#factor-level-deep-dive` (#514 merge 2/3).
3. **Long-run evidence** — ~~`evidence` and `jst-dashboard` render the **same** JST pervasiveness table, heatmap, and crisis timeline.~~ Resolved: `jst-dashboard` merged into `evidence.qmd#historical-evidence` (#514 merge 1/3).
4. ~~**Robustness & falsification** — `leaderboard`, `falsification`, `negative-results`: overlapping robustness metrics; `negative-results` is a subset of the `falsification` scorecard.~~ Resolved: `negative-results` merged into `falsification.qmd#failed-strategies` (#514 merge 3/3).

## Consolidation Proposal (15 → 11)

| # | Action | Rationale | Kept / lost |
|---|---|---|---|
| 1 | ~~**Merge `jst-dashboard` → `evidence`** (tabset)~~ **DONE** (#514 consolidation 1/3) | Identical JST outputs; no new information | All data kept; redirect stub replaces standalone page; `evidence.qmd#historical-evidence` is the new anchor |
| 2 | ~~**Merge `factor-max` + `drif` → `stock-backtest`** (Factor-Level tabset)~~ **DONE** (#514 consolidation 2/3) | `stock-backtest` already shows the 2×2 (Stock/Factor × MAX/DRIF) | All data kept as Factor-Level Deep Dive tabset; redirect stubs replace standalone pages; index links to `stock-backtest#factor-level-deep-dive` |
| 3 | ~~**Merge `negative-results` → `falsification`** (final "Failed Strategies" tab)~~ **DONE** (#514 consolidation 3/3) | `negative-results` copies the falsification scorecard + failure cards; detail cards already in `evidence.qmd` | Filtered scorecard + patterns + implications in `falsification.qmd#failed-strategies`; per-strategy failure cards remain in `evidence.qmd#negative-results`; redirect stub replaces standalone page |
| 4 | **Keep** `index`, `leaderboard`, `falsification`, `evidence`, `stock-backtest`, `macro-defense-rotation`, `momentum-prepeak`, `bdbb-sol`, `avoid-worst-days`, `quiz` | Distinct objective/audience each | — |

**Resulting 11-dashboard architecture (#514 consolidation complete, `failures` added, then `european-overlay` retired):** Portal (`index`) · Core (`leaderboard` → `falsification` → `failures` → `evidence`) · Signals (`stock-backtest`) · Exploratory (`macro-defense-rotation`, `momentum-prepeak`, `bdbb-sol`, `avoid-worst-days`) · Interactive (`quiz`).

## Template Recipe

Clone one of these chunks into a throwaway prototype (Phase 0 step 4), swap the
data with a stub, render, attach for approval.

| New output type | Template chunk | Why |
|---|---|---|
| Multi-strategy ranking table | `leaderboard.qmd` metrics table (~L115–158) | Generic `hd_dt()` ranking with colour bars; new strategy = new row |
| Robustness / CI assessment table | `leaderboard.qmd` bootstrap-CI table (~L318–336) | Conditional styling (red if CI crosses zero) |
| Multi-hypothesis comparison | `falsification.qmd` null-rejection heatmap (~L229–236) | `geom_tile` rejection-rate scale, facet by strategy |
| Alpha vs factor-exposure diagnosis | `falsification.qmd` FF alpha scatter (~L194–200) | Standard alpha/R² placement |
| Walk-forward estimator comparison | `falsification.qmd` covariance-regularisation block (~L410–468) | Comprehensive sample-vs-shrunk OOS template — **the model for #507's weight-stability diagnostic** |
| Asset-rotation selection | `stock-backtest.qmd` Factor-Level Deep Dive → Factor MAX tab, selection-frequency block | `group_by + count` bar, facet by signal |
| Causal-assumption documentation | `falsification.qmd` causal DAG + implications (~L581–737) | DAG + conditional-independence table with source links |

## Maintenance

- Update the relevant inventory row whenever a dashboard output changes.
- Every Phase 0 run appends its consolidation decision (step 5) — even "no
  change, because …".
- When a merge from the Consolidation Proposal ships, move the merged dashboard
  to a struck-through line with the absorbing target noted, and decrement the
  count.

**Consolidation decision, #625 (liquidity module):** no change to dashboard
count. `stk_max_adv_cap_impact` and, since the #625 Option A pipeline-wiring
PR, the dashboard-side liquidity module outputs (`equity_daily_liquidity_summary_tbl`,
`equity_daily_volume_stats`, both computed against `stk_universe`) are added
as a tab inside the existing `falsification.qmd`, not a new standalone
dashboard — this is the intended default per the `dashboard-output-first`
rule (extend, don't spin up). The original ingestion-side targets
(`liquidity_summary_tbl`, `volume_stats`, computed against `consolidated_equity`)
remain root-pipeline-only and are not displayed on any dashboard.

**Consolidation decision, #726/#728 (detection power + rigour coverage,
Phase 0 build, #735 prototype):** no change to dashboard count (11). Within
`leaderboard.qmd`, the Detection and Rigour verdicts are added as two new
columns on the existing "Full Period" ranking table (Detection immediately
right of Sharpe, per `detection-power-required` requirement 2), not a new
tab or dashboard. The standalone "Deflated Sharpe" tab in the Robustness
section is **removed** — its three numbers (deflated Sharpe, DSR p-value,
haircut %) now render as the Rigour badge's hover tooltip on the same row as
the Sharpe they qualify, with zero information loss (the tab's source data,
`strat_deflated_sharpe`, is unchanged; only its second, separately-navigated
rendering is retired). Net effect: `leaderboard.qmd` tab count within the
Robustness tabset drops from 5 to 4 (Bootstrap CI, Alpha Decay, Regime,
Kelly Sizing). The Mermaid relationship diagram from the #735 prototype
(Sharpe → detection-power verdict → rigour-coverage verdict → leaderboard
row) is **not** wired into `causal-diagrams.js` in this pass — that is a
separate, larger change (migrating node→file:line links into
`R/diagram_node_links.R`) tracked as a follow-up, not part of this build.

**Consolidation decision, #626 (leverage allocator, production
implementation following the #827 prototype's approved Phase 0):** no change
to dashboard count (11). The vol-normalised allocator's per-strategy gross
target (`R/plan_leverage.R`'s `compute_allocator_gross()`) is folded into a
single new `Gross (target)` badge column on the existing `leaderboard.qmd`
ranking table, immediately beside the renamed `Gross (now)` (was `Gross`)
column — the same "one badge column, not three raw ones" consolidation
`falsification.qmd`'s Detection/Rigour precedent (#726/#728) already
established, applied to the #827 prototype's own three-raw-column proposal
(Implied G_i / G_i @ backstop / Backstop binds?). Net column count on the
ranking table grows by one. The regime-stress-ratio diagnostic
(`compute_regime_stress_ratio()`) and the #827 prototype's relationship
diagram are **not** wired into a dashboard in this pass — they remain
future work for `falsification.qmd`'s existing "Strategy & Dashboard
Relationship Map" tab (`dag-portcons-mount`), tracked against #626/#719
rather than shipped speculatively here. The gross-exposure backstop level
itself is explicitly PROVISIONAL (#626 decision D1 remains open) and is
disclosed as such in both the badge tooltip and the table's dynamic
disclosure note — never presented as settled.

**Consolidation decision, strategy register and verdict (one home for strategy
status):** the dashboard count rises from 11 to 12 (`failures.qmd`), and three
overlapping failure records are retired in the same change, so net content
shrinks. Before this change a strategy's standing lived in three places that
disagreed: `falsification.qmd`'s "Failed Strategies" filter (`ff_alpha_tstat < 2.0`,
which covers only the 6 strategies the falsification pipeline tests), hand-typed
negative-result cards in `evidence.qmd`, and the research log. Now each strategy
has one computed verdict (`compute_strategy_verdict()`, R/strategy_verdict.R; target
`strategy_verdict`) and one human-written row in `data/strategy_register.csv` (reason,
date, issue; no metric values). `failures.qmd` is the single record;
`falsification.qmd` and `evidence.qmd` link to it, and the leaderboard's duplicate
"Falsification" section is replaced by a link to `falsification.qmd`. The
leaderboard's Full Period table gains a leading Verdict column and shows seven
columns by default, the rest stay available behind the Columns button (no data
removed). QA gate S51 (`qa_strategy_register`) fails when a strategy has no register
row, a row names an unknown strategy, or a Failed strategy has no reason.
The DSR p-value in the verdict is the published one for the 18 strategies that existed
when the admission gate began and the logged-trials one for any strategy admitted since
(#1279; `failures.qmd` shows which one it used next to each value).
Why a separate page rather than a tab: failures need their own URL for the index and
navigation, and the table is the same shape for every strategy, so it does not fit
the tab structure of either `falsification.qmd` or `evidence.qmd`. Candidate to
remove if the page proves redundant: the `Failed Strategies` heading in
`falsification.qmd` (now a one-paragraph pointer).

**Consolidation decision, pipeline-story navigation:** no change to dashboard
count (12). One site-wide navigation bar (`HD_SITE_NAV` in `vignette-shared.js`)
replaces the per-page "Home" link and the index "Links" page, which duplicated the
"Articles" cards. On `index.qmd` the two cards that pointed at the same
`stock-backtest#factor-level-deep-dive` anchor (Factor MAX, DRIF) became one card,
`momentum-prepeak`, `bdbb-sol` and `quiz` (previously unlinked) gained cards, and
the hand-typed dataset counts ("1,022 tickers", "949", "44 MB" and similar) were
replaced by a table derived from `hd_datasets()` and the parquet files. Inline CSS
that repeated `vignette-shared.css` was removed from the page headers; the color-scheme
include was dropped from every page because `docs/_quarto.yml` already injects it.
Candidate to remove if redundant: the `Pages` card grid on `index.qmd`, now that the
navigation bar lists the same pages.

**Consolidation decision, #1099 (Hyperliquid stablecoin data page):** the count rises by one
(`hyperliquid-data.qmd`; 13 real pages before it, because `hyperliquid.qmd` had not been listed).
Why a page and not a tab of `hyperliquid.qmd`: that page is built from the targets store by
`scripts/build.sh`, and this one reads published files at load, so a tab there would tie a weekly data
refresh to a store build. Later asset classes (perpetuals, equities) become sibling top-level tabs of
"Stablecoins" on this page, not further pages. No card is added to the `Pages` grid of `index.qmd`
(the navigation bar's Data menu reaches the page). Follow-ups, not in this change: remove the `Pages`
grid, and fold `hyperliquid.qmd` into this page as a second top-level tab once its inputs are published
files (count back to 13). Candidate to fold: the Volume and Liquidity proxy tabs, which each hold one
Metric table and one time series from the same two files.
